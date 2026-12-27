// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! SDFormat importer. The shared HCDF converter resolves model-frame joint
//! transforms and axis directions. Recover SDF-specific pivots and plugins here.
use anyhow::{Context, Result, bail, ensure};
use glam::{DQuat, DVec3, EulerRot};
use roxmltree::{Document, Node};
use rumoca_import_robot::{
    assembly::{Assembly, Pose, Shape},
    assets::Roots,
    numbers::{parse, real},
    package::{self, Options, Package},
    report::Report,
};
use std::{collections::BTreeMap, fs, path::Path};
mod plugins;

fn child<'a, 'i>(n: Node<'a, 'i>, tag: &str) -> Option<Node<'a, 'i>> {
    n.children().find(|c| c.has_tag_name(tag))
}
fn text<'a>(n: Node<'a, '_>, tag: &str) -> Option<&'a str> {
    child(n, tag)?.text().map(str::trim)
}
fn flag(n: Node<'_, '_>, name: &str) -> bool {
    matches!(text(n, name), Some("1" | "true"))
}

fn pose(node: Node<'_, '_>) -> Result<Pose> {
    let v = node.text().unwrap_or_default();
    let (position, rotation) = match node.attribute("rotation_format").unwrap_or("euler_rpy") {
        "euler_rpy" => {
            let [x, y, z, r, p, yaw] = parse(v)?;
            let scale = if matches!(node.attribute("degrees"), Some("true" | "1")) {
                std::f64::consts::PI / 180.
            } else {
                1.
            };
            (
                [x, y, z],
                DQuat::from_euler(EulerRot::ZYX, yaw * scale, p * scale, r * scale),
            )
        }
        "quat_xyzw" => {
            let [x, y, z, i, j, k, w] = parse(v)?;
            ([x, y, z], rumoca_import_robot::orientation([w, i, j, k])?)
        }
        other => bail!("unsupported rotation format {other}"),
    };
    Ok(Pose {
        position: position.into(),
        rotation,
    })
}

fn relative(n: Node<'_, '_>, default_frame: &str, frames: &BTreeMap<String, Pose>) -> Result<Pose> {
    let Some(p) = child(n, "pose") else {
        return frames
            .get(default_frame)
            .copied()
            .context("missing default frame");
    };
    let key = p
        .attribute("relative_to")
        .filter(|v| !v.is_empty())
        .unwrap_or(default_frame);
    Ok(frames
        .get(key)
        .with_context(|| format!("no resolved frame {key}"))?
        .then(pose(p)?))
}

fn frames(model: Node<'_, '_>) -> BTreeMap<String, Pose> {
    let mut found = BTreeMap::from([("__model__".into(), Pose::IDENTITY)]);
    let mut pending = model
        .children()
        .filter(|c| c.has_tag_name("link") || c.has_tag_name("frame") || c.has_tag_name("joint"))
        .collect::<Vec<_>>();
    loop {
        let old = pending.len();
        pending.retain(|&n| {
            let Some(key) = n.attribute("name") else {
                return false;
            };
            let default = text(n, "child")
                .or_else(|| n.attribute("attached_to"))
                .unwrap_or("__model__");
            if let Ok(at) = relative(n, default, &found) {
                found.insert(key.into(), at);
                return false;
            }
            true
        });
        if old == pending.len() {
            break;
        }
    }
    found
}

// Missing inertial fields use the SDFormat defaults. Leave automatic
// mass properties unresolved when there is no source tensor to import.
fn inertial_defaults(model: Node<'_, '_>, doc: &mut hcdformat::Hcdf) {
    let by_name: BTreeMap<_, _> = model
        .children()
        .filter(|n| n.has_tag_name("link"))
        .filter_map(|n| Some((n.attribute("name")?, n)))
        .collect();
    for c in &mut doc.comp {
        let Some(&link) = by_name.get(c.name.as_str()) else {
            continue;
        };
        if let Some(i) = child(link, "inertial")
            && (matches!(i.attribute("auto"), Some("true" | "1")) || flag(i, "auto"))
        {
            continue;
        }
        let m = c.inertial.get_or_insert_default();
        m.mass.get_or_insert_with(|| "1".into());
        m.inertia.get_or_insert_with(|| "1 0 0 1 0 1".into());
    }
}

fn placement(robot: &mut Assembly, model: Node<'_, '_>) -> Result<()> {
    let frames = frames(model);
    let joints: BTreeMap<_, _> = model
        .children()
        .filter(|n| n.has_tag_name("joint"))
        .filter_map(|n| Some((n.attribute("name")?, n)))
        .collect();
    let world = relative(
        model,
        "world",
        &BTreeMap::from([("world".into(), Pose::IDENTITY)]),
    )?;
    for link in &mut robot.links {
        let Some(&frame) = frames.get(&link.name) else {
            robot.report.warn(
                "sdf.frame",
                &link.name,
                "Could not resolve the link frame.",
                "Use parent, child or named model frames for poses.",
            );
            continue;
        };
        if let Some(parent) = &link.parent {
            if let Some(p) = frames.get(parent) {
                link.mount = p.inverse().then(frame);
            }
        } else {
            link.mount = world.then(frame);
        }
        if let Some(j) = link.joint.as_mut()
            && let Some(at) = frames.get(&j.name)
        {
            let local = frame.inverse().then(*at);
            j.pivot = local.position;
            if let Some(&source) = joints.get(j.name.as_str())
                && child(source, "axis")
                    .and_then(|n| child(n, "xyz"))
                    .is_none()
            {
                j.axis = local.rotation * DVec3::Z;
            }
        }
    }
    Ok(())
}

fn apply_hint(robot: &mut Assembly, h: hcdformat::VisualAssetHint) -> Result<()> {
    let link = robot
        .links
        .iter_mut()
        .find(|l| l.name == h.comp)
        .context("unknown visual link")?;
    let part = link
        .visuals
        .iter_mut()
        .find(|v| v.name == h.visual)
        .context("unknown visual")?;
    if let (Shape::Mesh(mesh), Some(v)) = (&mut part.shape, h.scale) {
        mesh.scale = DVec3::from(parse(&v)?);
    }
    if let Some(tint) = h.color {
        part.color = Some(parse(&tint)?);
    }
    if let Some(uri) = h.texture {
        robot.report.warn(
            "sdf.texture",
            &part.name,
            format!("External albedo {uri} is not embedded."),
            "Embed the texture in the visual GLB.",
        );
    }
    Ok(())
}

fn world_properties(root: Node<'_, '_>, robot: &mut Assembly) -> Result<()> {
    if root.has_tag_name("world") {
        let world = root;
        robot.gravity = text(world, "gravity").map(parse).transpose()?;
        robot.step = child(world, "physics")
            .and_then(|p| text(p, "max_step_size"))
            .map(real)
            .transpose()?;
    }
    Ok(())
}

fn note(report: &mut Report, model: &str, n: String) {
    if n.contains("root-comp <pose>")
        || n.contains("SDF joint frame is offset")
        || n.contains("carried on the asset side-channel")
        || n.ends_with("mesh -> <model uri> (GLB bake/@sha deferred to assets)")
        || n.contains("mesh <scale>")
        || n.contains("Gazebo sim config preserved")
        || n.ends_with(
            "parent 'world' has no frame in the model; origin expressed in the model frame",
        )
    {
        // These fields have dedicated native conversions above.
        return;
    }
    report.warn(
        "sdf.conversion",
        model,
        n,
        "Check the SDFormat source and generated entity.",
    );
}

pub fn parse_sdf(src: &str) -> Result<Assembly> {
    let document = Document::parse(src)?;
    let root = document.root_element();
    ensure!(root.has_tag_name("sdf"), "expected an <sdf> root");
    let model = child(root, "model")
        .or_else(|| {
            root.children()
                .filter(|w| w.has_tag_name("world"))
                .find_map(|w| child(w, "model"))
        })
        .context("no SDF model")?;
    let (mut doc, notes, hints) = hcdformat::from_sdf_str_with_assets(src)?;
    inertial_defaults(model, &mut doc);
    let mut robot = rumoca_import_hcdf::assembly(&doc);
    robot.self_collision = flag(model, "self_collide");
    for n in notes {
        note(&mut robot.report, &doc.name, n);
    }
    for hint in hints {
        if let Err(e) = apply_hint(&mut robot, hint) {
            robot.report.warn(
                "sdf.asset",
                &doc.name,
                e.to_string(),
                "Check scale and material metadata.",
            );
        }
    }
    if let Err(e) = placement(&mut robot, model) {
        robot.report.error(
            "sdf.pose",
            &doc.name,
            e.to_string(),
            "Resolve the model pose relative to world.",
        );
    }
    if let Err(e) = world_properties(model.parent().unwrap_or(root), &mut robot) {
        robot.report.warn(
            "sdf.physics",
            &doc.name,
            e.to_string(),
            "Set step and gravity in the receiving world.",
        );
    }
    if flag(model, "static") {
        robot.fixed_base = true;
        for link in &mut robot.links {
            link.joint = None;
        }
    }
    plugins::import(model, &mut robot);
    Ok(robot)
}

pub fn import(path: &Path, name: &str, options: &Options) -> Result<Package> {
    let roots = Roots::new(path, &options.asset_root)?;
    let robot = parse_sdf(&fs::read_to_string(path)?)?;
    package::build(robot, roots, name, options)
}
