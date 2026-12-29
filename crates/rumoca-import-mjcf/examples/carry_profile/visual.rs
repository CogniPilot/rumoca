// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{LINKS, Plant};
use anyhow::{Context, Result, ensure};
use rumoca_import_robot::{
    assembly::{Link, Shape},
    glb::Glb,
    stl,
};
use serde_json::json;
use std::{fs, path::Path};

pub(super) fn export(plant: &Plant, links: &[Link], directory: &Path, out: &Path) -> Result<()> {
    let mut file = Glb::default();
    file.nodes
        .push(json!({"name":"AgiBot","children":(1..=LINKS.len()).collect::<Vec<_>>()}));
    for name in LINKS {
        file.nodes.push(json!({"name":name,"children":[]}));
    }
    for link in links {
        let (owner, base) = plant.attached[&link.name];
        for part in &link.visuals {
            let Shape::Mesh(source) = &part.shape else {
                continue;
            };
            if source.uri.contains("hand_camera") {
                continue;
            }
            let name = Path::new(&source.uri).file_name().context("mesh name")?;
            let path = directory.join(name);
            let data = fs::read(&path).with_context(|| path.display().to_string())?;
            let mesh = stl::read(&data)?;
            let raw = part.color.unwrap_or([0.9, 0.9, 0.9, 1.]);
            let color = if raw[0] < 0.35 || link.name.contains("head") || owner == 0 {
                [0.024, 0.03, 0.04, 1.]
            } else {
                [0.9, 0.919, 0.94, 1.]
            };
            let index = file.mesh(&link.name, &mesh, color);
            let pose = base.then(part.pose);
            let id = file.nodes.len();
            file.nodes[owner + 1]["children"]
                .as_array_mut()
                .context("link children")?
                .push(json!(id));
            file.nodes
                .push(json!({"mesh":index,"translation":pose.position.to_array(),
              "rotation":pose.rotation.to_array(),"scale":source.scale.to_array()}));
        }
    }
    ensure!(file.nodes.len() > LINKS.len() + 1, "missing render meshes");
    fs::write(out.join("robot.glb"), file.finish()?)?;
    fs::write(
        out.join("rig.json"),
        serde_json::to_vec(&json!({"visualization":{"links":LINKS}}))?,
    )?;
    Ok(())
}
