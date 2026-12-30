// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Keep sensor channel order independent of body traversal order. Multiple
//! measurements on the same attachment share one MultiBodyLie site.
use crate::{assembly::Pose, literal::Literal, report::Report, tree::Tree};
use anyhow::{Context, Result};
use std::fmt::Write;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Measurement {
    SpecificForce,
    Gyro,
    LocalVelocity,
    WorldVelocity,
    WorldGyro,
    Up,
    WorldUp,
    Orientation,
    Position,
    Imu,
    Optical,
}

#[derive(Clone, Debug)]
pub struct Sensor {
    pub name: String,
    pub body: String,
    pub pose: Pose,
    pub measurement: Measurement,
}

#[derive(Debug, Default)]
pub(crate) struct Suite {
    imu: Vec<(usize, Pose)>,
    optical: Vec<(usize, Pose)>,
    channels: Vec<(String, String, usize)>,
}

impl Measurement {
    fn expression(self, i: usize) -> Option<(String, usize)> {
        let field = match self {
            Self::SpecificForce => "imuSpecificForce",
            Self::Gyro => "imuAngularVelocity",
            Self::LocalVelocity => "imuLinearVelocity",
            Self::WorldVelocity => "globalLinearVelocity",
            Self::WorldGyro => "globalAngularVelocity",
            Self::Up => "upVector",
            Self::WorldUp => "worldUp",
            Self::Orientation => return Some((format!("sensors.imuPose[{i},4:7]"), 4)),
            Self::Position => return Some((format!("sensors.imuPose[{i},1:3]"), 3)),
            Self::Imu | Self::Optical => return None,
        };
        Some((format!("sensors.{field}[{i},:]"), 3))
    }
}

impl Suite {
    fn add(&mut self, tree: &Tree, s: &Sensor) -> Result<()> {
        let &(body, at) = tree.frames.get(&s.body).context("sensor link not found")?;
        s.pose.validate()?;
        let local = at.then(s.pose);
        let sites = if s.measurement == Measurement::Optical {
            &mut self.optical
        } else {
            &mut self.imu
        };
        let i = match sites.iter().position(|(b, p)| {
            *b == body && p.position == local.position && p.rotation == local.rotation
        }) {
            Some(i) => i + 1,
            None => {
                sites.push((body, local));
                sites.len()
            }
        };
        if let Some((expr, width)) = s.measurement.expression(i) {
            self.channels.push((s.name.clone(), expr, width));
        }
        Ok(())
    }

    pub(crate) fn prepare(tree: &Tree, inputs: &[Sensor], report: &mut Report) -> Self {
        let mut suite = Self::default();
        for s in inputs {
            if let Err(e) = suite.add(tree, s) {
                report.error(
                    "sensor.frame",
                    &s.name,
                    e.to_string(),
                    "Check the mounting body and local frame.",
                );
            }
        }
        suite
    }

    pub(crate) fn fields(&self, fields: &mut Vec<String>) -> Result<()> {
        for (name, sites) in [("imu", &self.imu), ("optical", &self.optical)] {
            if sites.is_empty() {
                continue;
            }
            fields.push(format!("{name}Count={}", sites.len()));
            fields.push(format!(
                "{name}Body={}",
                sites.iter().map(|s| s.0).collect::<Vec<_>>().literal()?
            ));
            fields.push(format!(
                "{name}Offset={}",
                sites
                    .iter()
                    .map(|s| s.1.position.to_array())
                    .collect::<Vec<_>>()
                    .literal()?
            ));
            fields.push(format!(
                "{name}Quaternion={}",
                sites
                    .iter()
                    .map(|s| s.1.quaternion())
                    .collect::<Vec<_>>()
                    .literal()?
            ));
        }
        Ok(())
    }

    pub(crate) fn declare(&self, ports: &mut String, internal: &mut String) -> Result<()> {
        if self.imu.is_empty() && self.optical.is_empty() {
            return Ok(());
        }
        internal.push_str("    Rumoca.Simulation.Robotics.TreeSensors sensors(
      redeclare record RigData = Data,rig=rig,position=position,velocity=velocity,
      acceleration=acceleration,bodyPosition=bodyPosition,bodyRotation=bodyRotation,gravity=gravity);\n");
        if !self.channels.is_empty() {
            let size: usize = self.channels.iter().map(|x| x.2).sum();
            let expressions = self
                .channels
                .iter()
                .map(|c| c.1.as_str())
                .collect::<Vec<_>>()
                .join(",\n      ");
            writeln!(
                ports,
                "    output Real sensorData[{size}]=cat(1,\n      {expressions});"
            )?;
        }
        Ok(())
    }

    pub(crate) fn layout(&self) -> Vec<Channel> {
        let mut first = 1;
        self.channels
            .iter()
            .map(|(name, _, width)| {
                let channel = Channel {
                    name: name.clone(),
                    first,
                    width: *width,
                };
                first += width;
                channel
            })
            .collect()
    }
}

#[derive(Debug, Clone, serde::Serialize)]
pub struct Channel {
    pub name: String,
    /// Modelica indices start at one.
    pub first: usize,
    pub width: usize,
}
