// SPDX-License-Identifier: Apache-2.0
use super::*;
use std::collections::BTreeSet;

pub(crate) fn quaternion(node: Node) -> Result<[f64; 4]> {
    let [x, y, z, w] = rotation(node)?.to_array();
    Ok([w, x, y, z])
}

fn pose(node: Node, body: usize) -> Result<Value> {
    Ok(json!({"body":body,"position":xyz(node)?,"quaternion":quaternion(node)?}))
}

fn mount(node: Node, body: usize, id: &str, kind: &str) -> Result<Value> {
    let mut data = pose(node, body)?;
    data["id"] = json!(id);
    data["kind"] = json!(kind);
    Ok(data)
}

fn field(list: &[Value], key: &str) -> Value {
    Value::Array(list.iter().map(|m| m[key].clone()).collect())
}

fn contacts(tree: &mut Tree, profile: &Profile) -> Result<Vec<Value>> {
    let mut spheres = Vec::new();
    for (i, body) in tree.bodies.iter().enumerate() {
        for geom in body
            .children()
            .filter(|n| n.has_tag_name("geom") && n.attribute("type") == Some("sphere"))
        {
            let name = geom.attribute("name").unwrap_or("");
            if geom.attribute("class") == Some("visual") {
                continue;
            }
            if !name.ends_with(&profile.contact_suffix)
                || (!profile.contact_prefixes.is_empty()
                    && !profile.contact_prefixes.iter().any(|p| name.starts_with(p)))
            {
                continue;
            }
            let [radius] = vector(geom, "size", [0.])?;
            ensure!(radius > 0., "non-positive collision radius on {name}");
            spheres.push(json!({"body":i+1,"center":xyz(geom)?,"radius":radius}));
        }
    }
    ensure!(
        (profile.contact_prefixes.is_empty() && profile.contact_suffix.is_empty())
            || !spheres.is_empty(),
        "no matching contact spheres"
    );
    tree.data["spheres"] = json!(spheres.len());
    if !spheres.is_empty() {
        tree.data["sphereBody"] = field(&spheres, "body");
        tree.data["sphereCentre"] = field(&spheres, "center");
        tree.data["sphereRadius"] = field(&spheres, "radius");
    }
    Ok(spheres)
}

fn sensor_bindings(tree: &mut Tree, profile: &Profile) -> Result<Vec<Value>> {
    let mut imus = Vec::new();
    let mut optics = Vec::new();
    let mut ids = BTreeSet::new();
    for (i, body) in tree.bodies.iter().enumerate() {
        for node in body.children().filter(Node::is_element) {
            if node.has_tag_name("site")
                && let Some(id) = node.attribute("name")
                && profile.imu_sites.iter().any(|s| s == id)
            {
                ensure!(ids.insert(id), "duplicate sensor id {id}");
                imus.push(mount(node, i + 1, id, "imu")?);
            }
            if !node.has_tag_name("geom")
                || !matches!(node.attribute("class"), Some("visual") | None)
            {
                continue;
            }
            let Some([id, kind]) = node
                .attribute("mesh")
                .and_then(|name| profile.optics.get(name))
            else {
                continue;
            };
            ensure!(ids.insert(id.as_str()), "duplicate sensor id {id}");
            optics.push(mount(node, i + 1, id, kind)?);
            if profile.lidar.as_ref() == Some(id) {
                ensure!(
                    kind == "lidar" && profile.source.is_some(),
                    "invalid lidar binding {id}"
                );
                tree.data["lidarIndex"] = json!(optics.len());
            }
        }
    }
    imus.sort_by_key(|m| profile.imu_sites.iter().position(|id| m["id"] == *id));
    for (prefix, mounts) in [("imu", &imus), ("optical", &optics)] {
        if mounts.is_empty() {
            continue;
        }
        tree.data[format!("{prefix}Count")] = json!(mounts.len());
        for (name, key) in [
            ("Body", "body"),
            ("Offset", "position"),
            ("Quaternion", "quaternion"),
        ] {
            tree.data[format!("{prefix}{name}")] = field(mounts, key);
        }
    }
    imus.extend(optics);
    Ok(imus)
}

pub(super) struct Visual<'a> {
    pub body: usize,
    pub geom: Node<'a, 'a>,
    pub file: &'a str,
    pub scale: [f64; 3],
}

fn mesh_file<'a>(mesh: Node<'a, 'a>) -> Result<&'a str> {
    let file = attr(mesh, "file")?;
    ensure!(
        !file.is_empty()
            && !file.contains(['/', '\\', ':', '?', '#', '%'])
            && file != "."
            && file != ".."
            && !mesh.has_attribute("refpos")
            && !mesh.has_attribute("refquat"),
        "unsupported mesh frame or path {file}"
    );
    Ok(file)
}

pub(super) fn visuals<'a>(root: Node<'a, 'a>, tree: &Tree<'a>) -> Result<Vec<Visual<'a>>> {
    let mut meshes = BTreeMap::new();
    for mesh in root
        .children()
        .filter(|n| n.has_tag_name("asset"))
        .flat_map(|n| n.children())
        .filter(|n| n.has_tag_name("mesh"))
    {
        let name = attr(mesh, "name")?;
        ensure!(meshes.insert(name, mesh).is_none(), "duplicate mesh {name}");
    }
    let mut visuals = Vec::new();
    for (i, body) in tree.bodies.iter().enumerate() {
        for geom in body.children().filter(|n| {
            n.has_tag_name("geom")
                && n.has_attribute("mesh")
                && matches!(n.attribute("class"), Some("visual") | None)
        }) {
            let name = attr(geom, "mesh")?;
            let mesh = meshes
                .get(name)
                .with_context(|| format!("unknown visual mesh {name}"))?;
            visuals.push(Visual {
                body: i + 1,
                geom,
                file: mesh_file(*mesh)?,
                scale: vector(*mesh, "scale", [1.; 3])?,
            });
        }
    }
    Ok(visuals)
}

fn camera_views(interaction: &mut Value, camera: Option<(Node, usize)>) -> Result<()> {
    let Some(views) = interaction.get_mut("views").and_then(Value::as_array_mut) else {
        return Ok(());
    };
    for view in views.iter_mut().filter(|v| v["kind"] == "mounted") {
        let Some((node, body)) = camera else { continue };
        let offset = view
            .as_object_mut()
            .context("invalid view")?
            .remove("offset")
            .and_then(|v| v.as_f64())
            .unwrap_or(0.);
        let position = DVec3::from(xyz(node)?) + rotation(node)? * DVec3::X * offset;
        view["body"] = json!(body);
        view["position"] = json!(position.to_array());
        view["quaternion"] = json!(quaternion(node)?);
    }
    views.retain(|v| v["kind"] != "mounted" || camera.is_some());
    Ok(())
}

pub(super) fn build(
    root: Node,
    tree: &mut Tree,
    profile: &Profile,
    digest: &str,
    export: bool,
) -> Result<Value> {
    let spheres = contacts(tree, profile)?;
    if let Some(selection) = &profile.link_shells {
        ensure!(
            profile.source.is_some(),
            "link shells require a receiving Geometry record"
        );
        selection.bind(tree)?;
    }
    let sensors = sensor_bindings(tree, profile)?;
    if !export {
        return Ok(Value::Null);
    }
    let mut visuals = Vec::new();
    let mut camera = None;
    for part in self::visuals(root, tree)? {
        let mut view = pose(part.geom, part.body)?;
        view["mesh"] = json!(format!("meshes/{}", part.file));
        view["scale"] = json!(part.scale);
        view["color"] = json!(vector(part.geom, "rgba", [0.5, 0.5, 0.5, 1.])?);
        visuals.push(view);
        if part.geom.attribute("mesh") == profile.camera.as_deref() {
            camera = Some((part.geom, part.body));
        }
    }
    let mut interaction = profile.interaction.clone();
    camera_views(&mut interaction, camera)?;
    let names = tree
        .bodies
        .iter()
        .map(|n| attr(*n, "name"))
        .collect::<Result<Vec<_>>>()?;
    let inertia = tree.tensors.iter().flatten().flatten().collect::<Vec<_>>();
    Ok(
        json!({"mjcfSha256":digest,"license":profile.license,"bodyNames":names,
        "visuals":visuals,"sensors":sensors,"interaction":interaction,
        "physics":{"spatialInertia":inertia,"links":tree.links,"spheres":spheres}}),
    )
}
