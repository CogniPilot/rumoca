// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use anyhow::Result;
use rumoca_import_robot::package::Options;
use std::{fs, path::Path};

const LINKAGE: &str = include_str!("fixtures/linkage.hcdf");

#[test]
fn welded_markers_and_reversed_axes_reduce_to_one_coordinate() -> Result<()> {
    let fixture = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/linkage.hcdf");
    let options = Options {
        strict: true,
        ..Options::default()
    };
    let robot = rumoca_import_hcdf::import(&fixture, "Linkage", &options)?;
    assert!(robot.report.complete());
    let mo = robot.source;
    for fragment in [
        "bodies=4,",
        "joints=1,",
        "coordinate={1,2,3,4,5,6,7,7,7}",
        "multiplier={1.0,1.0,1.0,1.0,1.0,1.0,1.0,-1.0,-1.0}",
        "jointRange={{-1.1,1.2}}",
        "body={{3,4}},point={{{0.3,0.0,0.0},{0.0,0.2,0.0}}}",
        "mask={{1,1,1,1,1,0}},projected={1}",
        "Robotics.FloatingEntity",
    ] {
        assert!(mo.contains(fragment), "missing {fragment}");
    }
    Ok(())
}

#[test]
fn unequal_links_use_the_bilateral_solve_and_preserve_a_limit_finding() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let path = dir.path().join("skew.hcdf");
    fs::write(
        &path,
        LINKAGE
            .replace(
                "0.3 0 0\"/><axis xyz=\"0 0 -1",
                "0.34 0 0\"/><axis xyz=\"0 0 -1",
            )
            .replace(
                "tip\"/><origin xyz=\"0 0.2",
                "tip\"/><origin xyz=\"-0.04 0.2",
            ),
    )?;
    let robot = rumoca_import_hcdf::import(&path, "Skew", &Options::default())?;
    assert!(robot.source.contains("joints=3,"));
    assert!(robot.source.contains("projected={0}"));
    assert!(
        robot
            .report
            .findings
            .iter()
            .any(|f| f.code == "closure.limit")
    );
    assert!(!robot.report.has_errors());
    Ok(())
}

#[test]
fn no_fictitious_masses_for_prescribed_kinematics() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let path = dir.path().join("kinematic.hcdf");
    fs::write(
        &path,
        LINKAGE
            .lines()
            .filter(|s| !s.contains("<inertial>"))
            .collect::<Vec<_>>()
            .join("\n"),
    )?;
    let robot = rumoca_import_hcdf::import(&path, "Driven", &Options::default())?;
    assert_eq!(
        robot
            .report
            .findings
            .iter()
            .filter(|f| f.code == "mass.missing")
            .count(),
        3
    );
    assert!(robot.source.contains("joints=1,"));
    assert!(robot.source.contains("Robotics.KinematicEntity"));
    assert!(robot.report.has_errors());
    assert!(
        rumoca_import_hcdf::import(
            &path,
            "Driven",
            &Options {
                strict: true,
                ..Options::default()
            }
        )
        .is_err()
    );
    Ok(())
}

#[test]
fn unmasked_oblique_hinge_rotates_both_endpoints_into_a_common_basis() -> Result<()> {
    let xml = LINKAGE
        .replace("<constraint-axes>1 1 1 1 1 0</constraint-axes>", "")
        .replace(
            "0.3 0 0\"/><axis xyz=\"0 0 1\"",
            "0.3 0 0\"/><axis xyz=\"0.6 0 -0.8\"",
        );
    let doc = hcdformat::Hcdf::from_xml_str(&xml)?;
    let robot = rumoca_import_hcdf::assembly(&doc);
    let closing = &robot.closures[0];
    assert_eq!(closing.constrained, [true, true, true, true, true, false]);
    let normal = glam::DVec3::new(0.6, 0., -0.8);
    for frame in closing.frames {
        assert!((frame.rotation * glam::DVec3::Z - normal).length() < 1e-12);
    }
    Ok(())
}

#[test]
fn standalone_gyro_and_imu_preserve_channel_names_and_offsets() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let path = dir.path().join("sensors.hcdf");
    let xml = include_str!("fixtures/arm.hcdf").replace(
        "<comp name=\"arm\">",
        r#"<comp name="arm">
      <sensor name="wrist"><inertial type="gyro"><pose xyz="0.1 0 0"/></inertial></sensor>
      <sensor name="end"><inertial type="accel_gyro"><pose xyz="0.2 0 0"/></inertial></sensor>"#,
    );
    fs::write(&path, xml)?;
    let pkg = rumoca_import_hcdf::import(
        &path,
        "Arm",
        &Options {
            strict: true,
            ..Options::default()
        },
    )?;
    assert!(pkg.source.contains("imuCount=2"));
    assert!(
        pkg.source
            .contains("imuOffset={{0.1,0.0,0.0},{0.2,0.0,0.0}}")
    );
    let names: Vec<_> = pkg
        .report
        .sensor_channels
        .iter()
        .map(|c| (c.name.as_str(), c.first))
        .collect();
    assert_eq!(
        names,
        [("wrist.gyro", 1), ("end.accel", 4), ("end.gyro", 7)]
    );
    Ok(())
}
