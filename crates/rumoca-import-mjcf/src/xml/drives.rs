// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::attributes::{Defaults, Fields};
use anyhow::{Context, Result, bail, ensure};
use roxmltree::Node;
use rumoca_import_robot::{
    assembly::{Assembly, Controller, Coupling},
    numbers::{real, vector},
};
use std::collections::BTreeMap;

fn actuator(kind: &str, a: &Fields, limit: Option<[f64; 2]>) -> Result<Controller> {
    let gear = real(
        a.get("gear")
            .unwrap_or("1")
            .split_whitespace()
            .next()
            .context("empty gear")?,
    )?;
    ensure!(gear != 0., "zero gear");
    let mut ctrl = match kind {
        "motor" => Controller::effort(gear),
        "position" => {
            ensure!(
                a.get("dampratio").is_none() && a.number("timeconst", 0.)? == 0.,
                "damping ratio or filtered servo requires a custom drive"
            );
            let kp = a.number("kp", 1.)?;
            Controller::servo(gear, kp, kp, a.number("kv", 0.)?)
        }
        "velocity" => Controller::servo(gear, a.number("kv", 1.)?, 0., a.number("kv", 1.)?),
        "general" => {
            ensure!(
                a.get("dyntype").unwrap_or("none") == "none"
                    && a.get("gaintype").unwrap_or("fixed") == "fixed",
                "stateful or nonlinear general actuator"
            );
            let gain = crate::numbers(a.get("gainprm").unwrap_or("1"))?;
            let b = match a.get("biastype").unwrap_or("none") {
                "none" => vec![0.; 3],
                "affine" => crate::numbers(a.get("biasprm").unwrap_or("0 0 0"))?,
                _ => bail!("nonlinear general bias"),
            };
            ensure!(
                b.first() == Some(&0.) && !gain.is_empty(),
                "unsupported constant bias"
            );
            Controller::servo(
                gear,
                gain[0],
                -b.get(1).copied().unwrap_or(0.),
                -b.get(2).copied().unwrap_or(0.),
            )
        }
        other => bail!("unsupported actuator {other}"),
    };
    if let Some(range) = a.range("ctrl")? {
        ctrl.command = range;
    }
    if let Some(force) = a.range("force")? {
        ctrl.intersect_effort(force, gear)?;
    }
    if let Some(effort) = limit {
        ctrl.intersect_effort(effort, 1.)?;
    }
    Ok(ctrl)
}

pub(super) fn apply(
    robot: &mut Assembly,
    root: Node<'_, '_>,
    d: &Defaults,
    limits: &BTreeMap<String, [f64; 2]>,
) {
    for n in root
        .children()
        .filter(|n| n.has_tag_name("actuator"))
        .flat_map(|n| n.children().filter(Node::is_element))
    {
        let name = n.attribute("joint").unwrap_or_default();
        let Some(joint) = robot
            .links
            .iter_mut()
            .filter_map(|b| b.joint.as_mut())
            .find(|j| j.name == name && j.controller.is_none())
        else {
            robot.report.warn(
                "mjcf.transmission",
                n.attribute("name").unwrap_or(name),
                "No unique unused hinge for this actuator.",
                "Supply one actuator per hinge or connect a custom controller.",
            );
            continue;
        };
        match d
            .fields(n)
            .and_then(|a| actuator(n.tag_name().name(), &a, limits.get(name).copied()))
        {
            Ok(ctrl) => joint.controller = Some(ctrl),
            Err(e) => robot.report.warn(
                "mjcf.actuator",
                name,
                e.to_string(),
                "Connect the missing drive to the plant.",
            ),
        }
    }
}

fn mimic(robot: &mut Assembly, n: Node<'_, '_>) -> Result<()> {
    ensure!(n.has_tag_name("joint"), "unsupported equality type");
    let name = n.attribute("joint1").context("missing joint1")?;
    let source = n.attribute("joint2").context("missing second joint")?;
    let [b, s, x, y, z] = vector(n.attribute("polycoef"), [0., 1., 0., 0., 0.])?;
    ensure!([x, y, z] == [0.; 3], "nonlinear coupling");
    let ref0 = robot
        .links
        .iter()
        .filter_map(|l| l.joint.as_ref())
        .find(|j| j.name == source)
        .context("missing source")?
        .position;
    let mut joints = robot.links.iter_mut().filter_map(|l| l.joint.as_mut());
    let j = joints
        .find(|j| j.name == name)
        .context("missing follower")?;
    ensure!(j.coupling.is_none(), "multiple equalities");
    j.coupling = Some(Coupling {
        source: source.into(),
        scale: s,
        offset: b + j.position - s * ref0,
    });
    Ok(())
}

pub(super) fn constraints(robot: &mut Assembly, root: Node<'_, '_>) {
    for n in root
        .children()
        .filter(|n| n.has_tag_name("equality"))
        .flat_map(|n| n.children().filter(Node::is_element))
    {
        if n.attribute("active") == Some("false") {
            continue;
        }
        if let Err(e) = mimic(robot, n) {
            robot.report.warn(
                "mjcf.equality",
                n.attribute("name").unwrap_or("equality"),
                e.to_string(),
                "Supply a Modelica constraint or use an affine two-hinge equality.",
            );
        }
    }
    for n in root
        .children()
        .filter(|n| n.has_tag_name("contact"))
        .flat_map(|n| n.children().filter(Node::is_element))
    {
        if let (Some(a), Some(b)) = (n.attribute("body1"), n.attribute("body2")) {
            robot.exclusions.push((a.into(), b.into()));
        }
        if let (Some(a), Some(b)) = (n.attribute("geom1"), n.attribute("geom2")) {
            robot.pairs.push((a.into(), b.into()));
        }
    }
}
