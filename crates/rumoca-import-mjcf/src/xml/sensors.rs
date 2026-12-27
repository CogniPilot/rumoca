// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::attributes::Defaults;
use anyhow::{Context, Result, bail, ensure};
use roxmltree::Node;
use rumoca_import_robot::{
    assembly::{Assembly, Pose},
    sensors::{Measurement, Sensor},
};
use std::collections::BTreeMap;

#[derive(Default)]
pub(super) struct Sites(BTreeMap<String, (String, Pose)>);

impl Sites {
    pub(super) fn mount(
        &mut self,
        n: Node<'_, '_>,
        parent: Option<&str>,
        frame: Pose,
        d: &Defaults,
        robot: &mut Assembly,
    ) {
        let Some(body) = parent else {
            return;
        };
        let camera = n.has_tag_name("camera");
        let name = n.attribute("name").unwrap_or_default();
        if !camera && name.is_empty() {
            return;
        }
        let pose = match d.fields(n).and_then(|fields| d.pose(&fields)) {
            Ok(p) => frame.then(p),
            Err(e) => {
                robot.report.error(
                    "mjcf.site",
                    name,
                    e.to_string(),
                    "Provide a valid mounting transform.",
                );
                return;
            }
        };
        if camera {
            robot.sensors.push(Sensor {
                name: name.into(),
                body: body.into(),
                pose,
                measurement: Measurement::Optical,
            });
        } else if self.0.insert(name.into(), (body.into(), pose)).is_some() {
            robot.report.error(
                "mjcf.site",
                name,
                "Ambiguous site name.",
                "Give sites unique names.",
            );
        }
    }

    fn decode(&self, n: Node<'_, '_>, name: &str) -> Result<Sensor> {
        let tag = n.tag_name().name();
        let inverse = tag == "framezaxis"
            && n.attribute("objname") == Some("world")
            && n.attribute("reftype") == Some("site");
        let site = if inverse {
            n.attribute("refname")
        } else if n.attribute("objtype") == Some("site") {
            ensure!(
                n.attribute("refname").is_none(),
                "unsupported relative measurement"
            );
            n.attribute("objname")
        } else {
            n.attribute("site")
        }
        .context("expected a mounted site")?;
        let measurement = match tag {
            "accelerometer" => Measurement::SpecificForce,
            "gyro" => Measurement::Gyro,
            "velocimeter" => Measurement::LocalVelocity,
            "framepos" => Measurement::Position,
            "framequat" => Measurement::Orientation,
            "framezaxis" if inverse => Measurement::WorldUp,
            "framezaxis" => Measurement::Up,
            "framelinvel" => Measurement::WorldVelocity,
            "frameangvel" => Measurement::WorldGyro,
            _ => bail!("unsupported MJCF sensor {tag}"),
        };
        let (body, pose) = self
            .0
            .get(site)
            .with_context(|| format!("missing mounted site {site}"))?;
        Ok(Sensor {
            name: name.into(),
            body: body.clone(),
            pose: *pose,
            measurement,
        })
    }
}

pub(super) fn connect(root: Node<'_, '_>, sites: &Sites, robot: &mut Assembly) {
    let sensors = root
        .children()
        .filter(|n| n.has_tag_name("sensor"))
        .flat_map(|n| n.children().filter(Node::is_element));
    for (i, n) in sensors.enumerate() {
        let fallback = format!("sensor_{i}");
        let name = n.attribute("name").unwrap_or(&fallback);
        match sites.decode(n, name) {
            Ok(s) => robot.sensors.push(s),
            Err(e) => robot.report.warn(
                "mjcf.sensor",
                name,
                e.to_string(),
                "Connect the channel in Modelica.",
            ),
        }
        if ["cutoff", "delay", "interval", "noise"]
            .iter()
            .any(|&k| n.attribute(k).is_some())
        {
            robot.report.warn(
                "mjcf.sensor.conditioning",
                name,
                "Ideal continuous measurements only.",
                "Add the specified noise, delay, clipping or sampling.",
            );
        }
    }
}
