// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use hcdformat::model::{Sensor, enums::InertialSensorType};
use rumoca_import_robot::{
    assembly::Assembly,
    sensors::{Measurement, Sensor as Attachment},
};

fn unsupported(s: &Sensor) -> bool {
    !s.em.is_empty()
        || !s.rf.is_empty()
        || !s.chemical.is_empty()
        || !s.force.is_empty()
        || !s.encoder.is_empty()
        || !s.temperature.is_empty()
        || !s.radiation.is_empty()
        || !s.audio.is_empty()
        || !s.tactile.is_empty()
        || !s.fluid.is_empty()
}

fn attach(
    robot: &mut Assembly,
    body: &str,
    name: String,
    pose: Option<&hcdformat::Pose>,
    measurement: Measurement,
) {
    match super::pose(pose) {
        Ok(pose) => robot.sensors.push(Attachment {
            name,
            body: body.into(),
            pose,
            measurement,
        }),
        Err(e) => robot.report.error(
            "hcdf.sensor.pose",
            &name,
            e.to_string(),
            "Supply a finite sensor pose in the component frame.",
        ),
    }
}

pub(super) fn add(robot: &mut Assembly, component: &hcdformat::Comp) {
    let body = component.name.as_str();
    for (idx, s) in component.sensor.iter().enumerate() {
        let name = s
            .name
            .clone()
            .unwrap_or_else(|| format!("{body}.sensor{}", idx + 1));
        if unsupported(s) {
            robot.report.warn(
                "hcdf.sensor.category",
                &name,
                "Only mounted accelerometers, gyros and optical frame poses are wired.",
                "Connect the other transducers to the corresponding ECS components.",
            );
        }
        let mut ideal = s.update_rate.is_some();
        for (i, imu) in s.inertial.iter().enumerate() {
            let base = if s.inertial.len() > 1 {
                format!("{name}.{}", i + 1)
            } else {
                name.clone()
            };
            ideal |= imu.driver.is_some() || imu.accel.is_some() || imu.gyro.is_some();
            if !matches!(imu.type_, Some(InertialSensorType::Gyro)) {
                attach(
                    robot,
                    body,
                    format!("{base}.accel"),
                    imu.pose.as_ref(),
                    Measurement::SpecificForce,
                );
            }
            if !matches!(imu.type_, Some(InertialSensorType::Accel)) {
                attach(
                    robot,
                    body,
                    format!("{base}.gyro"),
                    imu.pose.as_ref(),
                    Measurement::Gyro,
                );
            }
        }
        if ideal {
            robot.report.warn(
                "hcdf.sensor.ideal",
                &name,
                "Measurements are ideal and synchronous with the plant.",
                "Add the specified sampling clock, driver and calibration or noise model.",
            );
        }
        for optical in &s.optical {
            attach(
                robot,
                body,
                name.clone(),
                optical.pose.as_ref(),
                Measurement::Optical,
            );
            robot.report.warn(
                "hcdf.sensor.optical",
                &name,
                "Only the housing pose is imported.",
                "Set the camera or lidar intrinsics and connect an ECS renderer.",
            );
        }
    }
}
