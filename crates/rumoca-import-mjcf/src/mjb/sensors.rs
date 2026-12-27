// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! MuJoCo 3.17 sensor and object identifiers, from the same mjtype.h
//! revision as the binary layout. Only map channels whose frame is known.
use super::Model;
use anyhow::{Context, Result, ensure};
use rumoca_import_robot::{
    assembly::{Assembly, Pose},
    orientation,
    sensors::{Measurement, Sensor},
};

const SITE: i32 = 6;
const WORLD: i32 = 0;

fn measurement(
    kind: i32,
    object: i32,
    id: i32,
    reference: i32,
    relative_to: i32,
) -> Option<(Measurement, usize)> {
    if matches!(object, 1 | 2) && id == WORLD && kind == 30 && reference == SITE {
        return Some((Measurement::WorldUp, relative_to.try_into().ok()?));
    }
    if object != SITE || relative_to >= 0 {
        return None;
    }
    let channel = match kind {
        1 => Measurement::SpecificForce,
        2 => Measurement::LocalVelocity,
        3 => Measurement::Gyro,
        26 => Measurement::Position,
        27 => Measurement::Orientation,
        30 => Measurement::Up,
        31 => Measurement::WorldVelocity,
        32 => Measurement::WorldGyro,
        _ => return None,
    };
    Some((channel, id.try_into().ok()?))
}

impl Model<'_> {
    pub(super) fn sensors(&self, robot: &mut Assembly, bodies: &[String]) -> Result<()> {
        let names = self.names("name_sensoradr")?;
        let kind = self.ints("sensor_type", 1)?;
        let objects = self.ints("sensor_objtype", 1)?;
        let ids = self.ints("sensor_objid", 1)?;
        let reference = self.ints("sensor_reftype", 1)?;
        let reference_id = self.ints("sensor_refid", 1)?;
        let delay = self.numbers("sensor_delay")?;
        let cutoff = self.numbers("sensor_cutoff")?;
        let interval = self.reals::<2>("sensor_interval")?;
        let site_body = self.ints("site_bodyid", 1)?;
        let point = self.reals::<3>("site_pos")?;
        let rotation = self.reals::<4>("site_quat")?;
        for (i, name) in names.into_iter().enumerate() {
            let name = if name.is_empty() {
                format!("sensor_{i}")
            } else {
                name.into()
            };
            let Some((measurement, site)) =
                measurement(kind[i], objects[i], ids[i], reference[i], reference_id[i])
            else {
                robot.report.warn(
                    "mjb.sensor",
                    &name,
                    format!("Unsupported sensor type {} or reference frame.", kind[i]),
                    "Connect a sensor in Modelica or select a body-mounted site.",
                );
                continue;
            };
            let index = usize::try_from(*site_body.get(site).context("missing MJB sensor site")?)?;
            ensure!(index < bodies.len(), "invalid MJB sensor body");
            if delay[i] != 0. || cutoff[i] != 0. || interval[i][0] > 0. {
                robot.report.warn(
                    "mjb.sensor.conditioning",
                    &name,
                    "Ideal continuous measurements only.",
                    "Add the specified delay, clipping or sampling.",
                );
            }
            let pose = Pose {
                position: point[site].into(),
                rotation: orientation(rotation[site])?,
            };
            robot.sensors.push(Sensor {
                name,
                body: bodies[index].clone(),
                pose,
                measurement,
            });
        }
        Ok(())
    }
}
