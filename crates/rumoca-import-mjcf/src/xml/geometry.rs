// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{
    attributes::{Defaults, Fields},
    inertia,
};
use crate::numbers;
use anyhow::{Context, Result, bail, ensure};
use glam::{DQuat, DVec3};
use roxmltree::Node;
use rumoca_import_robot::{
    assembly::{Collision, Link, Mass, Mesh, Part, Pose, Shape},
    numbers::parse,
    orientation,
    report::Report,
};
use std::{
    collections::{BTreeMap, BTreeSet},
    path::Path,
};

#[derive(Default)]
pub(super) struct Assets {
    meshes: BTreeMap<String, (Shape, Pose)>,
    colors: BTreeMap<String, [f64; 4]>,
    pub pairs: BTreeSet<String>,
}

fn mesh(a: &Fields, d: &Defaults) -> Result<(String, Shape, Pose)> {
    let name = a
        .get("name")
        .or_else(|| Path::new(a.get("file")?).file_stem()?.to_str())
        .context("unnamed mesh")?;
    let scale = DVec3::from(a.array("scale", [1.; 3])?);
    let frame = Pose {
        position: a.xyz("refpos")?,
        rotation: orientation(a.array("refquat", [1., 0., 0., 0.])?)?,
    };
    let shape = if let Some(file) = a.get("file") {
        let uri = Path::new(&d.mesh_dir)
            .join(file)
            .to_string_lossy()
            .into_owned();
        Shape::Mesh(Mesh {
            uri,
            scale,
            digest: None,
        })
    } else {
        let values = numbers(a.at("vertex")?)?;
        ensure!(values.len().is_multiple_of(3), "incomplete vertex data");
        let vertices = values
            .as_chunks::<3>()
            .0
            .iter()
            .map(|p| (DVec3::from_array(*p) * scale).as_vec3().to_array())
            .collect();
        let indices = a
            .at("face")?
            .split_whitespace()
            .map(str::parse)
            .collect::<Result<_, _>>()?;
        Shape::Triangles { vertices, indices }
    };
    shape.validate()?;
    Ok((name.into(), shape, frame.inverse()))
}

impl Assets {
    fn add(&mut self, node: Node<'_, '_>, d: &Defaults, report: &mut Report) -> Result<()> {
        let a = d.fields(node)?;
        if node.has_tag_name("material") {
            let name = a.at("name")?;
            self.colors.insert(name.into(), a.array("rgba", [1.; 4])?);
            if a.get("texture").is_some() {
                report.warn(
                    "mjcf.texture",
                    name,
                    "Used material color only.",
                    "Embed the material in a GLB for textured visuals.",
                );
            }
        } else if node.has_tag_name("mesh") {
            let (name, shape, at) = mesh(&a, d)?;
            self.meshes.insert(name, (shape, at));
        }
        Ok(())
    }

    pub(super) fn collect(root: Node<'_, '_>, d: &Defaults, report: &mut Report) -> Self {
        let mut ctx = Self::default();
        for n in root
            .children()
            .filter(|n| n.has_tag_name("asset"))
            .flat_map(|n| n.children().filter(Node::is_element))
        {
            if let Err(e) = ctx.add(n, d, report) {
                report.error(
                    "mjcf.asset",
                    n.attribute("name").unwrap_or("asset"),
                    format!("{e:#}"),
                    "Check the material, mesh path and scale.",
                );
            }
        }
        for n in root.descendants().filter(|n| n.has_tag_name("pair")) {
            ctx.pairs.extend(
                ["geom1", "geom2"]
                    .iter()
                    .filter_map(|&k| n.attribute(k).map(String::from)),
            );
        }
        ctx
    }

    fn part(&self, a: &Fields, d: &Defaults, name: String) -> Result<Part> {
        let mat = a
            .get("material")
            .map(|key| {
                self.colors
                    .get(key)
                    .copied()
                    .with_context(|| format!("unknown material {key}"))
            })
            .transpose()?;
        let color = a.get("rgba").map(parse).transpose()?.or(mat);
        let mut pose = d.pose(a)?;
        let kind = a.get("type").unwrap_or(if a.get("mesh").is_some() {
            "mesh"
        } else {
            "sphere"
        });
        let size = numbers(a.get("size").unwrap_or(""))?;
        let radius = size.first().copied().unwrap_or(0.);
        let mut length = 2. * size.get(1).copied().unwrap_or(0.);
        if let Some(s) = a.get("fromto") {
            let [x, y, z, u, v, w] = parse(s)?;
            let start = DVec3::new(x, y, z);
            let end = DVec3::new(u, v, w);
            let direction = (end - start)
                .try_normalize()
                .context("coincident endpoints")?;
            pose.position = (start + end) * 0.5;
            pose.rotation = DQuat::from_rotation_arc(DVec3::Z, direction);
            length = start.distance(end);
            ensure!(
                matches!(kind, "capsule" | "cylinder"),
                "unsupported fromto on {kind}"
            );
        }
        let shape = match kind {
            "mesh" => {
                let key = a.at("mesh")?;
                let (shape, frame) = self
                    .meshes
                    .get(key)
                    .with_context(|| format!("undefined mesh {key}"))?;
                pose = pose.then(*frame);
                shape.clone()
            }
            "capsule" => Shape::Capsule { radius, length },
            "cylinder" => Shape::Cylinder { radius, length },
            "sphere" => Shape::Sphere(radius),
            "box" => Shape::Box(2. * a.xyz("size")?),
            "ellipsoid" => Shape::Ellipsoid(a.xyz("size")?),
            _ => bail!("unsupported shape {kind}"),
        };
        shape.validate()?;
        Ok(Part {
            name,
            pose,
            shape,
            color,
        })
    }

    pub(super) fn geometry(
        &self,
        n: Node<'_, '_>,
        link: &mut Link,
        d: &Defaults,
        report: &mut Report,
    ) -> Result<()> {
        let mut visuals = Vec::new();
        let mut inferred = Vec::new();
        let explicit = n.children().find(|c| c.has_tag_name("inertial"));
        for (i, g) in n.children().filter(|n| n.has_tag_name("geom")).enumerate() {
            let name = g
                .attribute("name")
                .map(String::from)
                .unwrap_or_else(|| format!("{}/geom{i}", link.name));
            let parsed = d
                .fields(g)
                .and_then(|a| Ok((self.part(&a, d, name.clone())?, a)));
            let (part, a) = match parsed {
                Ok(p) => p,
                Err(e) => {
                    report.error(
                        "mjcf.geom",
                        &name,
                        format!("Skipped geometry. {e:#}"),
                        "Check dimensions, asset names, orientation and defaults.",
                    );
                    continue;
                }
            };
            if explicit.is_none() && a.integer("group", 0)? <= 5 {
                inferred.extend(infer(&part, &a, report));
            }
            let group = a.integer("contype", 1)?;
            let mask = a.integer("conaffinity", 1)?;
            let collision = group != 0 || mask != 0 || self.pairs.contains(&part.name);
            let visual = a.integer("group", 0)? <= 2 && part.color.is_none_or(|c| c[3] > 0.);
            if visual {
                visuals.push((collision, part.clone()));
            }
            if collision {
                link.collisions.push(Collision { part, group, mask });
            }
        }
        let have_visuals = visuals.iter().any(|(c, _)| !*c);
        link.visuals = visuals
            .into_iter()
            .filter_map(|(c, p)| (!c || !have_visuals).then_some(p))
            .collect();
        if let Some(node) = explicit {
            link.mass = Some(inertia::explicit(d, &d.fields(node)?)?);
        } else if !inferred.is_empty() {
            link.mass = Some(inertia::combine(&inferred)?);
        }
        Ok(())
    }
}

fn infer(part: &Part, a: &Fields, report: &mut Report) -> Option<Mass> {
    match inertia::inferred(part, a) {
        Ok(m) => m,
        Err(e) => {
            report.error(
                "mjcf.volume",
                &part.name,
                e.to_string(),
                "Provide explicit inertial data.",
            );
            None
        }
    }
}
