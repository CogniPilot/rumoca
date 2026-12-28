// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{child, flag, text};
use anyhow::{Context, Result, ensure};
use roxmltree::Node;
use rumoca_import_robot::{
    assembly::{Assembly, Controller, Drive},
    numbers::scalar,
};

fn set(plugin: Node<'_, '_>, kind: &str, robot: &mut Assembly) -> Result<()> {
    let parameter = |key, fallback| scalar(text(plugin, key), fallback);
    let speed = kind == "JointController";
    ensure!(
        speed || matches!(kind, "JointPositionController" | "ApplyJointForce"),
        "No Modelica implementation registered for this plugin."
    );
    ensure!(
        parameter("joint_index", 0.)? == 0.,
        "Only single-axis controllers are supported."
    );
    ensure!(
        !flag(plugin, "use_velocity_commands") && (!speed || flag(plugin, "use_force_commands")),
        "This plugin directly prescribes velocity. The receiving plant accepts force commands."
    );
    let mut controller = Controller::effort(1.);
    if kind != "ApplyJointForce" {
        controller.drive = Drive::SampledPid {
            period: robot.step.unwrap_or(0.001),
            speed,
            p: parameter("p_gain", 1.)?,
            i: parameter("i_gain", if speed { 0. } else { 0.1 })?,
            d: parameter("d_gain", if speed { 0. } else { 0.01 })?,
            integral: [parameter("i_min", -1.)?, parameter("i_max", 1.)?],
            offset: parameter("cmd_offset", 0.)?,
        };
        controller.effort = [parameter("cmd_min", -1000.)?, parameter("cmd_max", 1000.)?];
        controller.target = parameter(
            if speed {
                "initial_velocity"
            } else {
                "initial_position"
            },
            0.,
        )?;
    }
    ensure!(child(plugin, "joint_name").is_some(), "Missing joint_name.");
    for n in plugin.children().filter(|v| v.has_tag_name("joint_name")) {
        let name = n.text().context("Empty joint_name.")?.trim();
        let joint = robot
            .links
            .iter_mut()
            .filter_map(|l| l.joint.as_mut())
            .find(|j| j.name == name)
            .with_context(|| format!("No active hinge named {name}."))?;
        ensure!(
            joint.controller.is_none(),
            "Multiple controllers for {name}."
        );
        joint.controller = Some(controller.clone());
        robot.report.note(
            "sdf.drive",
            name,
            format!("Mapped {kind} to a Modelica drive. Use System.command in tree order."),
        );
    }
    Ok(())
}

pub(crate) fn import(root: Node<'_, '_>, robot: &mut Assembly) {
    for plugin in root.descendants().filter(|n| n.has_tag_name("plugin")) {
        let name = plugin
            .attribute("name")
            .or_else(|| plugin.attribute("filename"))
            .unwrap_or("<unnamed>");
        let kind = name.rsplit("::").next().unwrap_or(name);
        if let Err(e) = set(plugin, kind, robot) {
            robot.report.warn("sdf.plugin",name,e.to_string(),
                "Connect a Modelica component to the entity or supply a supported force controller.");
        }
    }
}
