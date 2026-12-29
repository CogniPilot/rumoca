use super::{Layout, Result, integer, schema::array};
use serde_json::Value;
use std::collections::VecDeque;

fn accessor<'a>(value: &Value, layouts: &'a [Layout]) -> Result<&'a Layout> {
    layouts
        .get(integer(value)?)
        .ok_or_else(|| "Missing attribute accessor".into())
}

fn attributes(row: &Value, layouts: &[Layout], instances: bool) -> Result<usize> {
    let attrs = row.as_object().ok_or("Missing glTF attributes")?;
    let mut count = None;
    for (name, idx) in attrs {
        let layout = accessor(idx, layouts)?;
        if count.is_some_and(|n| n != layout.count) {
            return Err("Mismatched glTF attribute counts".into());
        }
        count = Some(layout.count);
        let valid = match name.as_str() {
            "POSITION" | "NORMAL" | "TRANSLATION" | "SCALE" => layout.size == 3,
            "ROTATION" | "TANGENT" | "JOINTS_0" | "WEIGHTS_0" => layout.size == 4,
            s if s.starts_with("TEXCOORD_") => layout.size == 2,
            s if s.starts_with("COLOR_") => matches!(layout.size, 3 | 4),
            _ => true,
        };
        if !valid {
            return Err(format!("Invalid component count for {name}"));
        }
    }
    if !instances && !attrs.contains_key("POSITION") {
        return Err("Missing primitive POSITION".into());
    }
    count.ok_or_else(|| "Empty glTF attributes".into())
}

fn primitive(row: &Value, layouts: &[Layout]) -> Result<()> {
    if row["mode"] != 4 || row.get("targets").is_some() {
        return Err("Expected glTF triangles without morph targets".into());
    }
    let vertices = attributes(&row["attributes"], layouts, false)?;
    let count = if let Some(indices) = row.get("indices") {
        let a = accessor(indices, layouts)?;
        if a.normalized || a.size != 1 || !matches!(a.component, 5121 | 5123 | 5125) {
            return Err("Invalid glTF index layout".into());
        }
        a.count
    } else {
        vertices
    };
    if count % 3 != 0 {
        return Err("Incomplete triangle list".into());
    }
    Ok(())
}

fn hierarchy(nodes: &[Value], layouts: &[Layout]) -> Result<()> {
    // Topological order avoids unbounded recursion on deeply nested files.
    let mut parents = vec![0usize; nodes.len()];
    for node in nodes {
        for child in array(node, "children")? {
            parents[integer(child)?] += 1;
        }
        if let Some(instance) = node.get("instances") {
            attributes(instance, layouts, true)?;
        }
    }
    let mut roots = VecDeque::new();
    for (i, n) in parents.iter().enumerate() {
        if *n == 0 {
            roots.push_back(i);
        }
        if *n > 1 {
            return Err("A glTF node has multiple parents".into());
        }
    }
    let mut reached = 0;
    while let Some(i) = roots.pop_front() {
        reached += 1;
        for child in array(&nodes[i], "children")? {
            roots.push_back(integer(child)?);
        }
    }
    if reached != nodes.len() {
        return Err("Cycle in glTF nodes".into());
    }
    Ok(())
}

pub(super) fn scene(root: &Value, layouts: &[Layout]) -> Result<()> {
    hierarchy(array(root, "nodes")?, layouts)?;
    for mesh in array(root, "meshes")? {
        for item in array(mesh, "primitives")? {
            primitive(item, layouts)?;
        }
    }
    for skin in array(root, "skins")? {
        let n = array(skin, "joints")?.len();
        if n == 0 {
            return Err("Missing glTF skin joints".into());
        }
        if let Some(idx) = skin.get("inverseBindMatrices") {
            let a = accessor(idx, layouts)?;
            if a.size != 16 || a.component != 5126 || a.count < n {
                return Err("Invalid inverse bind matrices".into());
            }
        }
    }
    for image in array(root, "images")? {
        let embedded = image.get("bufferView").is_some();
        let external = image["uri"].as_str().is_some_and(|s| !s.is_empty());
        if embedded == external {
            return Err("Expected a URI or an embedded glTF image".into());
        }
    }
    Ok(())
}
