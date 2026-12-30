// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use crate::{
    assembly::{Assembly, Controller, Drive},
    literal::Literal,
    tree::Tree,
};
use anyhow::{Result, ensure};
use glam::DMat3;
use std::fmt::Write;

fn table<T: Literal>(data: Vec<T>, empty: &str) -> Result<String> {
    if data.is_empty() {
        Ok(empty.into())
    } else {
        data.literal()
    }
}

fn attachments(tree: &Tree) -> Result<String> {
    let links = &tree.closures;
    let pair = links.iter().map(|c| c.bodies).collect::<Vec<_>>();
    let point = links
        .iter()
        .map(|c| c.attachments.map(|p| p.position.to_array()))
        .collect::<Vec<_>>();
    let basis = links
        .iter()
        .map(|c| {
            c.attachments
                .map(|p| DMat3::from_quat(p.rotation).transpose().to_cols_array_2d())
        })
        .collect::<Vec<_>>();
    let mask = links
        .iter()
        .map(|c| c.mask.map(i32::from))
        .collect::<Vec<_>>();
    let projected = links
        .iter()
        .map(|c| i32::from(c.reduced))
        .collect::<Vec<_>>();
    Ok(format!(
        "Rumoca.MultiBodyLie.LoopClosure.Attachments(
        count={},body={},point={},
        basis={},mask={},projected={})",
        links.len(),
        pair.literal()?,
        point.literal()?,
        basis.literal()?,
        mask.literal()?,
        projected.literal()?
    ))
}

fn record(tree: &Tree, colliders: &str) -> Result<String> {
    let c = &tree.coordinates;
    let packed = &c.packed;
    let bodies = &tree.bodies;
    let joints = &tree.joints;
    let root = bodies[0].mount;
    let initial = [
        root.position.to_array().as_slice(),
        root.quaternion().as_slice(),
        &c.positions,
    ]
    .concat();
    let mut fields = Vec::new();
    macro_rules! field {
        ($name:ident,$value:expr) => {
            fields.push(format!("{}={}", stringify!($name), $value))
        };
    }
    field!(bodies, bodies.len());
    field!(joints, c.positions.len());
    field!(physicalEntries, packed.targets.len());
    field!(entries, packed.columns.len());
    field!(spheres, 0);
    field!(
        parent,
        bodies
            .iter()
            .map(|b| b.parent)
            .collect::<Vec<_>>()
            .literal()?
    );
    field!(
        offset,
        table(
            bodies[1..]
                .iter()
                .map(|b| b.mount.position.to_array())
                .collect(),
            "zeros(0,3)"
        )?
    );
    field!(
        mount,
        table(
            bodies[1..]
                .iter()
                .map(|b| DMat3::from_quat(b.mount.rotation)
                    .transpose()
                    .to_cols_array_2d())
                .collect(),
            "zeros(0,3,3)"
        )?
    );
    field!(
        axis,
        table(
            joints.iter().map(|j| j.axis.to_array()).collect(),
            "zeros(0,3)"
        )?
    );
    field!(
        inertia,
        bodies
            .iter()
            .map(|b| b.inertia)
            .collect::<Vec<_>>()
            .literal()?
    );
    field!(
        armature,
        table(joints.iter().map(|j| j.armature).collect(), "zeros(0)")?
    );
    field!(
        damping,
        table(joints.iter().map(|j| j.damping).collect(), "zeros(0)")?
    );
    field!(coordinate, c.map.literal()?);
    field!(multiplier, c.scale.literal()?);
    field!(angleOffset, table(c.offset.clone(), "zeros(0)")?);
    field!(rowStart, packed.starts.literal()?);
    field!(column, packed.columns.literal()?);
    field!(targetSlot, packed.targets.literal()?);
    field!(multiplicity, packed.multiplicity.literal()?);
    tree.sensors.fields(&mut fields)?;
    field!(initialPosition, initial.literal()?);
    if !tree.closures.is_empty() {
        field!(closures, attachments(tree)?);
    }
    field!(jointRange, table(c.ranges.clone(), "zeros(0,2)")?);
    Ok(format!(
        "  record Data\n    extends Rumoca.MultiBodyLie.FloatingTree(\n      {}{colliders});\n  end Data;\n",
        fields.join(",\n      ")
    ))
}

fn drive(controller: &Controller) -> Result<String> {
    let mut params = Vec::new();
    match controller.drive {
        Drive::Effort { gear } => params.push(format!("gain={}", gear.literal()?)),
        Drive::Affine {
            gain,
            stiffness,
            damping,
        } => params.push(format!(
            "gain={},stiffness={},damping={}",
            gain.literal()?,
            stiffness.literal()?,
            damping.literal()?
        )),
        Drive::SampledPid {
            period,
            speed,
            p,
            i,
            d,
            integral,
            offset,
        } => {
            return Ok(format!(
                "period={},speedControl={},kp={},ki={},kd={},integralRange={},feedforward={},effortRange={}",
                period.literal()?,
                speed,
                p.literal()?,
                i.literal()?,
                d.literal()?,
                integral.literal()?,
                offset.literal()?,
                controller.effort.literal()?
            ));
        }
    }
    for (name, range) in [
        ("commandRange", controller.command),
        ("effortRange", controller.effort),
    ] {
        ensure!(range[0] <= range[1], "invalid {name}");
        params.push(format!("{name}={}", range.literal()?));
    }
    Ok(params.join(","))
}

fn entity(tree: &Tree, fixed: bool) -> Result<String> {
    let c = &tree.coordinates;
    let mut text = String::from("  model System\n");
    let mut internal = String::new();
    let mut efforts = vec![Vec::new(); c.positions.len()];
    let mut targets = Vec::new();
    for (i, joint) in tree.joints.iter().enumerate() {
        let Some(ref ctrl) = joint.controller else {
            continue;
        };
        let index = c.map[i + 6];
        targets.push(ctrl.target);
        let k = targets.len();
        let factor = c.scale[i + 6].literal()?;
        let offset = c.offset[i].literal()?;
        let kind = if matches!(ctrl.drive, Drive::SampledPid { .. }) {
            "SampledJointDrive"
        } else {
            "JointDrive"
        };
        writeln!(
            internal,
            "    Rumoca.Simulation.Robotics.{kind} drive{k}(\n      {},
      command=command[{k}],angle=({factor})*position[{}]+({offset}),
      velocity=({factor})*velocity[{index}]);",
            drive(ctrl)?,
            index + 1
        )?;
        efforts[index - 7].push(format!("({factor})*drive{k}.effort"));
    }
    let force = efforts
        .iter()
        .map(|v| {
            if v.is_empty() {
                "0.0".into()
            } else {
                v.join("+")
            }
        })
        .collect::<Vec<_>>();
    let effort = if force.is_empty() {
        "zeros(6)".into()
    } else {
        format!("cat(1,zeros(6),{{{}}})", force.join(",\n        "))
    };
    writeln!(
        text,
        "    extends Rumoca.Simulation.Robotics.FloatingEntity(
      redeclare record RigData = Data,fixedBase={fixed},effort={effort});"
    )?;
    if !targets.is_empty() {
        writeln!(
            text,
            "    input Real command[{}]={};",
            targets.len(),
            targets.literal()?
        )?;
    }
    tree.sensors.declare(&mut text, &mut internal)?;
    if !internal.is_empty() {
        text.push_str("  protected\n");
        text.push_str(&internal);
    }
    text.push_str("  end System;\n");
    Ok(text)
}

pub(crate) fn source(
    name: &str,
    within: &str,
    robot: &Assembly,
    tree: &Tree,
    colliders: &str,
) -> Result<(String, String)> {
    let mut text = String::new();
    let mut order = String::new();
    if !within.is_empty() {
        writeln!(text, "within {within};")?;
    } else {
        text.push_str("within;\n");
    }
    writeln!(text, "package {name}")?;
    if let Some(ref tables) = robot.training_data {
        writeln!(
            text,
            "{}",
            tables.strip_prefix("within;\n").unwrap_or(tables)
        )?;
        order.push_str("TrainingData\n");
    }
    text.push_str(&record(tree, colliders)?);
    let fixed = robot.fixed_base;
    writeln!(
        text,
        "  model Plant\n    extends Rumoca.Simulation.Robotics.FloatingPlant(redeclare record RigData = Data,fixedBase={fixed});\n  end Plant;"
    )?;
    if tree.needs_inertia(fixed) {
        text.push_str("  model System \"Prescribed motion until inertial properties are supplied\"\n    extends Rumoca.Simulation.Robotics.KinematicEntity(redeclare record RigData = Data);\n  end System;\n");
    } else {
        text.push_str(&entity(tree, fixed)?);
    }
    let g = robot.gravity.map(|v| -v[2]).unwrap_or(9.80665);
    let step = robot.step.unwrap_or(0.001);
    ensure!(step > 0., "invalid simulation step");
    writeln!(
        text,
        "  model Example
    extends Rumoca.Simulation.Robotics.Scenario(
      redeclare model PlatformType = System,world(g={}));
    annotation(experiment(StopTime=1.0,Interval={}));
  end Example;\nend {name};",
        g.literal()?,
        step.literal()?
    )?;
    order.push_str("Data\nPlant\nSystem\nExample\n");
    Ok((text, order))
}
