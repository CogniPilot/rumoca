// SPDX-License-Identifier: Apache-2.0
//! Offline glTF export of the MJCF body's initial joint configuration.
use super::*;
use rumoca_import_robot::{glb::Glb, stl};
use std::path::Path;

fn body_nodes(root: Node, tree: &Tree) -> Result<Vec<Value>> {
    let q = tree.initial(root)?;
    let mut children = vec![Vec::new(); tree.bodies.len() + 1];
    for (i, &parent) in tree.parents.iter().enumerate() {
        children[parent].push(i + 1);
    }
    let to_y_up = DQuat::from_mat3(&DMat3::from_cols(-DVec3::Z, -DVec3::X, DVec3::Y));
    let mut nodes =
        vec![json!({"name":"FLU","rotation":to_y_up.to_array(),"children":children[0]})];
    for (i, &body) in tree.bodies.iter().enumerate() {
        let (offset, orientation) = if i == 0 {
            (
                [q[0], q[1], q[2]],
                DQuat::from_xyzw(q[4], q[5], q[6], q[3]).normalize(),
            )
        } else {
            let axis = DVec3::from(vector(tree.joints[i - 1], "axis", [0., 0., 1.])?).normalize();
            (
                xyz(body)?,
                rotation(body)? * DQuat::from_axis_angle(axis, q[i + 6]),
            )
        };
        nodes.push(json!({"name":attr(body,"name")?,"translation":offset,
            "rotation":orientation.to_array(),"children":children[i+1]}));
    }
    Ok(nodes)
}

fn color(root: Node, geom: Node) -> Result<[f64; 4]> {
    let class = geom.attribute("class");
    let default = root
        .descendants()
        .find(|n| n.has_tag_name("default") && n.attribute("class") == class)
        .and_then(|n| n.children().find(|g| g.has_tag_name("geom")));
    let name = geom
        .attribute("material")
        .or_else(|| default.and_then(|d| d.attribute("material")));
    let mut rgba = [0.5, 0.5, 0.5, 1.];
    if let Some(name) = name {
        let mat = root
            .descendants()
            .find(|n| n.has_tag_name("material") && n.attribute("name") == Some(name))
            .with_context(|| format!("unknown material {name}"))?;
        rgba = vector(mat, "rgba", rgba)?;
    } else if let Some(d) = default {
        rgba = vector(d, "rgba", rgba)?;
    }
    let rgba = vector(geom, "rgba", rgba)?;
    ensure!(
        rgba.iter().all(|c| (0.0..=1.0).contains(c)),
        "invalid color"
    );
    Ok(rgba)
}

fn local_mesh(dir: &Path, file: &str) -> Result<stl::Mesh> {
    let path = dir
        .join(file)
        .canonicalize()
        .with_context(|| format!("reading {file}"))?;
    ensure!(
        path.parent() == Some(dir) && path.is_file(),
        "expected a local file in {}",
        dir.display()
    );
    ensure!(
        file.to_ascii_lowercase().ends_with(".stl"),
        "expected a binary STL: {file}"
    );
    stl::read(&fs::read(path)?).context(file.to_owned())
}

pub(super) fn bake(root: Node, tree: &Tree, dir: &Path) -> Result<Vec<u8>> {
    let dir = dir.canonicalize()?;
    let mut glb = Glb::default();
    glb.nodes = body_nodes(root, tree)?;
    let mut cache = BTreeMap::new();
    for part in scene::visuals(root, tree)? {
        let rgba = color(root, part.geom)?;
        ensure!(
            part.scale.iter().all(|s| *s > 0.),
            "expected positive visual scale"
        );
        let key = (part.file, rgba.map(f64::to_bits));
        let mesh = match cache.get(&key) {
            Some(&index) => index,
            None => {
                let surface = local_mesh(&dir, part.file)?;
                let index = glb.mesh(part.file, &surface, rgba);
                cache.insert(key, index);
                index
            }
        };
        let child = glb.nodes.len();
        glb.nodes[part.body]["children"]
            .as_array_mut()
            .unwrap()
            .push(json!(child));
        glb.nodes.push(
            json!({"name":part.file,"mesh":mesh,"translation":xyz(part.geom)?,
            "rotation":rotation(part.geom)?.to_array(),"scale":part.scale}),
        );
    }
    for node in &mut glb.nodes {
        if node["children"].as_array().is_some_and(Vec::is_empty) {
            node.as_object_mut().unwrap().remove("children");
        }
    }
    glb.finish()
}
