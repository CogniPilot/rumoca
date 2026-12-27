// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Native HCDF hardware descriptions to Rumoca articulated entities.
use anyhow::{Context, Result, ensure};
use glam::{DMat3, DQuat, DVec3, EulerRot};
use hcdformat::{
    Hcdf, compose,
    model::enums::{BodyFrame, JointType, WorldFrame},
};
use rumoca_import_robot::{
    assembly::{Assembly, Closure, Controller, Coupling, Joint, Link, Pose},
    assets::Roots,
    numbers::{real, scalar, vector},
    package::{self, Options, Package},
    report::Report,
};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    path::Path,
};
mod geometry;
mod sensors;

fn pose(raw: Option<&hcdformat::Pose>) -> Result<Pose> {
    let Some(v) = raw else {
        return Ok(Pose::IDENTITY);
    };
    let rotation = if let Some([x, y, z, w]) = v.quat {
        rumoca_import_robot::orientation([w, x, y, z])?
    } else {
        let [r, p, y] = v.rpy.unwrap_or_default();
        DQuat::from_euler(EulerRot::ZYX, y, p, r)
    };
    let result = Pose {
        rotation,
        position: v.xyz.unwrap_or_default().into(),
    };
    result.validate()?;
    Ok(result)
}

fn hinge(j: &hcdformat::Joint, name: &str, report: &mut Report) -> Result<Option<Joint>> {
    match j.type_ {
        Some(JointType::Fixed) => return Ok(None),
        Some(JointType::Continuous | JointType::Revolute) => {}
        ref other => anyhow::bail!("unsupported joint {other:?}"),
    }
    let axis = j.axis.as_ref().and_then(|a| a.xyz.as_deref());
    let mut result = Joint::new(name.into(), DVec3::from(vector(axis, [1., 0., 0.])?))?;
    if let Some(limit) = &j.limit
        && !matches!(j.type_, Some(JointType::Continuous))
        && let (Some(a), Some(b)) = (&limit.lower, &limit.upper)
    {
        let range = [real(a)?, real(b)?];
        ensure!(range[0] < range[1], "invalid joint limits");
        result.range = Some(range);
    }
    if let Some(d) = &j.dynamics {
        result.damping = scalar(d.damping.as_deref(), 0.)?;
        if scalar(d.friction.as_deref(), 0.)? != 0.
            || scalar(d.spring_stiffness.as_deref(), 0.)? != 0.
        {
            report.warn(
                "hcdf.passive",
                name,
                "Preserved damping only.",
                "Add passive spring and friction loads.",
            );
        }
    }
    if let Some(m) = &j.mimic {
        result.coupling = Some(Coupling {
            source: m.joint.clone().context("missing source for mimic")?,
            scale: scalar(m.multiplier.as_deref(), 1.)?,
            offset: scalar(m.offset.as_deref(), 0.)?,
        });
    }
    Ok(Some(result))
}

fn closure(
    j: &hcdformat::Joint,
    name: &str,
    parent: &str,
    child: &str,
    report: &mut Report,
) -> Result<Closure> {
    let spec = j.loop_.as_ref().context("missing loop declaration")?;
    let mut axis = None;
    let mut range = None;
    let mut locked = [true; 6];
    match j.type_ {
        Some(JointType::Fixed) => {}
        Some(JointType::Continuous | JointType::Revolute) => {
            let joint = hinge(j, name, report)?.context("invalid closing hinge")?;
            range = joint.range;
            axis = Some(joint.axis);
            let k = joint.axis.abs().max_position();
            locked[3 + k] = false;
            if joint.damping != 0. || joint.armature != 0. || joint.coupling.is_some() {
                report.warn(
                    "hcdf.loop.drive",
                    name,
                    "Only the passive constraint is applied on this edge.",
                    "Move the damper, rotor inertia or coupling to a tree joint.",
                );
            }
        }
        _ => ensure!(
            spec.constraint_axes.is_some(),
            "a loop mask is required for this joint type"
        ),
    }
    if let Some(mask) = &spec.constraint_axes {
        let bits = mask.split_whitespace().collect::<Vec<_>>();
        ensure!(
            bits.len() == 6 && bits.iter().all(|v| matches!(*v, "0" | "1")),
            "expected six binary constraint axes"
        );
        locked = std::array::from_fn(|i| bits[i] == "1");
    }
    ensure!(locked.iter().any(|&v| v), "no constrained axes");
    let mut frames = [pose(j.origin.as_ref())?, Pose::IDENTITY];
    // A hinge without a mask leaves rotation about its actual axis free.
    // Express both attachments in the same basis with that axis as z.
    if let Some(normal) = axis
        && spec.constraint_axes.is_none()
        && normal
            .cross(DVec3::AXES[normal.abs().max_position()])
            .length()
            > 1e-12
    {
        let x = DVec3::AXES[normal.abs().min_position()]
            .cross(normal)
            .normalize();
        let basis = DMat3::from_cols(x, normal.cross(x), normal);
        let align = Pose {
            rotation: DQuat::from_mat3(&basis),
            position: DVec3::ZERO,
        };
        frames = frames.map(|p| p.then(align));
        locked = [true, true, true, true, true, false];
        axis = Some(DVec3::Z);
    }
    Ok(Closure {
        name: name.into(),
        links: [parent.into(), child.into()],
        frames,
        constrained: locked,
        hinge: axis,
        range,
    })
}

fn connect(robot: &mut Assembly, doc: &Hcdf) {
    let ids: BTreeMap<_, _> = robot
        .links
        .iter()
        .enumerate()
        .map(|(i, l)| (l.name.clone(), i))
        .collect();
    let mut connected = BTreeSet::new();
    for (i, j) in doc.joint.iter().enumerate() {
        let name = j.name.clone().unwrap_or_else(|| format!("joint_{i}"));
        let parent = j
            .parent
            .as_ref()
            .and_then(|p| p.comp.as_deref())
            .unwrap_or_default();
        let child = j
            .child
            .as_ref()
            .and_then(|p| p.comp.as_deref())
            .unwrap_or_default();
        let Some(&index) = ids.get(child) else {
            robot.report.error(
                "hcdf.child",
                &name,
                format!("Unknown child {child}."),
                "Check the child component reference.",
            );
            continue;
        };
        if j.loop_.is_some() {
            match closure(j, &name, parent, child, &mut robot.report) {
                Ok(c) => robot.closures.push(c),
                Err(e) => robot.report.error(
                    "hcdf.loop",
                    &name,
                    e.to_string(),
                    "Supply the two endpoint frames and a valid constraint mask.",
                ),
            }
            continue;
        }
        if !connected.insert(index) {
            robot.report.warn(
                "hcdf.loop",
                &name,
                "Multiple incoming tree joints.",
                "Mark the closing edge with a loop declaration.",
            );
            continue;
        }
        let link = &mut robot.links[index];
        match pose(j.origin.as_ref()) {
            Ok(p) => link.mount = p,
            Err(e) => robot.report.error(
                "hcdf.origin",
                &name,
                e.to_string(),
                "Repair the origin rotation.",
            ),
        }
        if parent == "world" && !ids.contains_key(parent) {
            robot.fixed_base = !matches!(j.type_, Some(JointType::Free));
            if !matches!(j.type_, Some(JointType::Free | JointType::Fixed)) {
                robot.report.warn(
                    "hcdf.world",
                    &name,
                    "Treated the base as welded.",
                    "Add a base link for the world joint.",
                );
            }
            continue;
        }
        link.parent = Some(parent.into());
        match hinge(j, &name, &mut robot.report) {
            Ok(joint) => link.joint = joint,
            Err(e) => robot.report.error(
                "hcdf.joint",
                &name,
                format!("{e:#}. Locked at the mount."),
                "Use a supported joint or supply the missing articulation.",
            ),
        }
    }
}

fn actuate(doc: &Hcdf, robot: &mut Assembly) {
    for t in &doc.transmission {
        let name = t.name.as_deref().unwrap_or("transmission");
        let id = t.joint.first().and_then(|j| j.ref_.as_deref());
        let joint = robot
            .links
            .iter_mut()
            .filter_map(|l| l.joint.as_mut())
            .find(|j| Some(j.name.as_str()) == id);
        let gain = scalar(t.reduction.as_deref(), 1.)
            .and_then(|r| Ok(r * scalar(t.efficiency.as_deref(), 1.)?));
        if t.motor.len() == 1
            && t.joint.len() == 1
            && let Some(j) = joint
            && j.controller.is_none()
            && let Ok(gear) = gain
            && gear != 0.
        {
            j.controller = Some(Controller::effort(gear));
            robot.report.note(
                "hcdf.transmission",
                name,
                "Command is motor torque at the input of the ideal gear.",
            );
            if t.backlash.is_some() {
                robot.report.warn(
                    "hcdf.backlash",
                    name,
                    "No backlash in the ideal gear.",
                    "Supply a compliant transmission.",
                );
            }
        } else {
            robot.report.warn(
                "hcdf.transmission",
                name,
                "Could not build an independent gear.",
                "Check the joint, motor, reduction and efficiency or supply coupled dynamics.",
            );
        }
    }
    let home = doc
        .state
        .iter()
        .find(|s| matches!(s.default.as_deref(), Some("true" | "1")))
        .or_else(|| doc.state.iter().find(|s| s.name.as_deref() == Some("home")));
    if let Some(state) = home {
        for v in &state.joint_position {
            let name = v.joint.as_deref().unwrap_or_default();
            if let Some(j) = robot
                .links
                .iter_mut()
                .filter_map(|l| l.joint.as_mut())
                .find(|j| j.name == name)
                && let Ok(value) = real(v.value.as_deref().unwrap_or_default())
            {
                j.position = value;
            } else {
                robot.report.warn(
                    "hcdf.state",
                    name,
                    "Skipped a joint position.",
                    "Check the joint name and value.",
                );
            }
        }
    }
}

/// Convert a parsed hardware tree. The SDFormat importer uses this same path.
pub fn assembly(doc: &Hcdf) -> Assembly {
    let mut robot = Assembly {
        license: doc.license.clone(),
        self_collision: true,
        ..Assembly::default()
    };
    for c in &doc.comp {
        let mut link = Link {
            name: c.name.clone(),
            ..Link::default()
        };
        if let Some(inertial) = &c.inertial {
            match geometry::mass(inertial) {
                Ok(mass) => link.mass = Some(mass),
                Err(e) => robot.report.error(
                    "hcdf.mass",
                    &c.name,
                    e.to_string(),
                    "Check mass, inertial origin and tensor.",
                ),
            }
        }
        geometry::add(&mut link, c, doc, &mut robot.report);
        sensors::add(&mut robot, c);
        if c.software.is_some() || !c.extension.is_empty() {
            robot.report.warn(
                "hcdf.component",
                &c.name,
                "Software and extensions require separate implementations.",
                "Connect the software or extension models to the entity.",
            );
        }
        robot.links.push(link);
    }
    connect(&mut robot, doc);
    for l in robot.links.iter_mut().filter(|l| l.parent.is_none()) {
        if matches!(doc.body_frame, Some(BodyFrame::FRD)) {
            l.mount.rotation *= DQuat::from_rotation_x(std::f64::consts::PI);
        }
        if matches!(doc.world_frame, Some(WorldFrame::NED)) {
            l.mount.position =
                DVec3::new(l.mount.position.y, l.mount.position.x, -l.mount.position.z);
        }
    }
    if let Some(disabled) = &doc.self_collision_disable {
        robot.exclusions = disabled
            .pair
            .iter()
            .filter_map(|p| p.comp1.clone().zip(p.comp2.clone()))
            .collect();
    }
    actuate(doc, &mut robot);
    robot
}

fn include(doc: &mut Hcdf, roots: &Roots, base: &Path, report: &mut Report) {
    let mut loader = |key: &str, _: &Path| {
        let (_, bytes) = roots.read(None, key).map_err(|e| e.to_string())?;
        let xml = std::str::from_utf8(&bytes).map_err(|e| e.to_string())?;
        let parsed = Hcdf::from_xml_str(xml).map_err(|e| e.to_string())?;
        Ok((parsed, Some(compose::content_sha(&bytes))))
    };
    match compose::flatten_with(doc, base, &mut loader) {
        Ok(notes) => {
            for n in notes {
                report.warn(
                    "hcdf.include",
                    &doc.name,
                    n,
                    "Review local include paths and digests.",
                );
            }
        }
        Err(e) => report.error(
            "hcdf.include",
            &doc.name,
            e,
            "Resolve the include locally and verify its digest.",
        ),
    }
}

pub fn import(path: &Path, name: &str, options: &Options) -> Result<Package> {
    let roots = Roots::new(path, &options.asset_root)?;
    let mut doc = Hcdf::from_xml_str(&fs::read_to_string(path)?)?;
    let mut report = Report::default();
    if !doc.include.is_empty() {
        include(
            &mut doc,
            &roots,
            path.canonicalize()?.parent().context("missing parent")?,
            &mut report,
        );
    }
    if let Err(errors) = hcdformat::validate_structural(&doc) {
        for e in errors {
            report.error("hcdf.structure", &doc.name, e, "Check the HCDF schema.");
        }
    }
    for issue in hcdformat::validate_semantic(&doc) {
        let text = format!("{} {}", issue.code, issue.message);
        match issue.level {
            hcdformat::Level::Warning => report.warn(
                "hcdf.semantic",
                &doc.name,
                text,
                "Review the referenced HCDF element.",
            ),
            hcdformat::Level::Error => report.error(
                "hcdf.semantic",
                &doc.name,
                text,
                "Repair the referenced HCDF element.",
            ),
        }
    }
    let mut robot = assembly(&doc);
    if robot
        .links
        .iter()
        .any(|l| l.parent.is_none() && l.mass.is_none())
    {
        robot.fixed_base = true;
        report.note(
            "hcdf.base",
            &doc.name,
            "Assumed a welded base for a root without inertial data.",
        );
    }
    robot.report.findings.extend(report.findings);
    package::build(robot, roots, name, options)
}
