// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use crate::{
    assembly::{Part, Pose, Shape},
    assets::Cache,
    glb::Glb,
    report::Report,
    thumbnail::{self, Instance, Preview},
    tree::Tree,
};
use anyhow::{Result, ensure};
use glam::{DMat3, DQuat, DVec3};
use serde_json::{Value, json};

struct Scene {
    glb: Glb,
    items: Vec<Instance>,
}

impl Scene {
    fn new(tree: &Tree) -> Self {
        let mut glb = Glb::default();
        let axes = DQuat::from_mat3(&DMat3::from_cols(-DVec3::Z, -DVec3::X, DVec3::Y));
        glb.nodes
            .push(json!({"name":"FLU","rotation":axes.to_array(),"children":[]}));
        for (i, body) in tree.bodies.iter().enumerate() {
            let frame = tree.initial(i);
            let mut node = local(&body.name, frame);
            node["children"] = json!([]);
            glb.nodes.push(node);
            add_child(&mut glb, body.parent, i + 1);
        }
        Self { glb, items: vec![] }
    }

    fn attach(&mut self, parent: usize, at: Pose, p: &Part, cache: &mut Cache) -> Result<()> {
        p.pose.validate()?;
        if let Some(rgba) = p.color {
            ensure!(
                rgba.iter().all(|v| (0.0..=1.).contains(v)),
                "invalid material color"
            );
        }
        let item = Instance {
            world: at.then(p.pose),
            surfaces: cache.shapes(&p.shape)?,
            tint: p.color,
        };
        for surface in item.surfaces.iter() {
            let mut node = local(&p.name, p.pose);
            node["mesh"] = json!(self.glb.textured_mesh(
                &p.name,
                &surface.mesh,
                item.color(surface),
                surface.texture.as_ref()
            ));
            let index = self.glb.nodes.len();
            self.glb.nodes.push(node);
            add_child(&mut self.glb, parent, index);
        }
        self.items.push(item);
        Ok(())
    }

    fn parts(
        &mut self,
        parent: usize,
        at: Pose,
        parts: &[Part],
        cache: &mut Cache,
        report: &mut Report,
    ) {
        for part in parts {
            if let Err(e) = self.attach(parent, at, part, cache) {
                report.error(
                    "visual.asset",
                    &part.name,
                    format!("Skipped visual. {e:#}"),
                    "Check dimensions, mesh URI, digest and --asset-root.",
                );
            }
        }
    }
}

fn local(name: &str, at: Pose) -> Value {
    json!({"name":name,"translation":at.position.to_array(),"rotation":at.rotation.to_array()})
}

fn add_child(glb: &mut Glb, parent: usize, child: usize) {
    glb.nodes[parent]["children"]
        .as_array_mut()
        .expect("body node")
        .push(json!(child));
}

pub(crate) fn generate(
    tree: &Tree,
    cache: &mut Cache,
    report: &mut Report,
) -> Result<(Vec<u8>, Preview)> {
    let mut scene = Scene::new(tree);
    let mut worlds = vec![Pose::IDENTITY];
    for (i, body) in tree.bodies.iter().enumerate() {
        let world = worlds[body.parent].then(tree.initial(i));
        worlds.push(world);
        let before = scene.items.len();
        scene.parts(i + 1, world, &body.visuals, cache, report);
        if before == scene.items.len() && !body.collisions.is_empty() {
            report.note(
                "visual.collision",
                &body.name,
                "Using collision shapes as the preview geometry.",
            );
            for shape in &body.collisions {
                let mut part = shape.part.clone();
                part.color = Some([0.26, 0.51, 0.62, 1.]);
                scene.parts(i + 1, world, &[part], cache, report);
            }
        }
    }
    if scene
        .items
        .iter()
        .all(|i| i.surfaces.iter().all(|s| i.color(s)[3] <= 0.))
    {
        report.warn(
            "visual.frames",
            "model",
            "No visible geometry. Showing pivot markers.",
            "Supply visuals or collision geometry to replace the markers.",
        );
        let span = worlds[1..]
            .iter()
            .map(|p| p.position.distance(worlds[1].position))
            .fold(0f64, f64::max);
        for (i, &pose) in worlds.iter().enumerate().skip(1) {
            scene.attach(
                i,
                pose,
                &Part {
                    name: "pivot".into(),
                    pose: Pose::IDENTITY,
                    shape: Shape::Sphere((span * 0.035).max(0.005)),
                    color: Some([0.86, 0.41, 0.03, 1.]),
                },
                cache,
            )?;
        }
    }
    for node in &mut scene.glb.nodes {
        if node.get("children").is_some_and(|v| v == &json!([])) {
            node.as_object_mut().expect("scene node").remove("children");
        }
    }
    Ok((scene.glb.finish()?, thumbnail::render(&scene.items)?))
}
