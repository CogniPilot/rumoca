// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use anyhow::Result;
use rumoca_import_robot::package::Options;
use rumoca_import_sdf::{import, parse_sdf};
use std::fs;

const ARM: &str = include_str!("fixtures/arm.sdf");

#[test]
fn joint_mount_torque_controller_and_ideal_imu_are_imported() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let path = dir.path().join("arm.sdf");
    let sensor = r#"<sensor name="wrist" type="imu"><pose>0 0 0.05 0 0 0</pose><imu/></sensor>"#;
    fs::write(
        &path,
        ARM.replace(
            "<visual name=\"forearm\">",
            &format!("{sensor}<visual name=\"forearm\">"),
        ),
    )?;
    let pkg = import(
        &path,
        "Arm",
        &Options {
            strict: true,
            ..Default::default()
        },
    )?;
    assert_eq!(pkg.report.command_joints, ["elbow"]);
    assert_eq!(pkg.report.sensor_channels.len(), 2);
    assert_eq!(pkg.report.sensor_channels[1].first, 4);
    let (ports, internal) = pkg
        .source
        .split_once("  protected\n")
        .expect("robot internals");
    for expected in [
        "imuCount=1",
        "imuOffset={{0.25,0.0,0.05}}",
        "input Real command[1]={0.3}",
        "output Real sensorData[6]",
    ] {
        assert!(ports.contains(expected), "missing {expected}");
    }
    assert!(internal.contains("Robotics.SampledJointDrive drive1("));
    assert!(internal.contains("kp=12.0,ki=0.5,kd=0.7"));
    assert!(internal.contains("Robotics.TreeSensors sensors("));
    Ok(())
}

#[test]
fn sdf_defaults_are_used_only_for_the_underlying_sdf_links() -> Result<()> {
    let s = r#"<sdf version="1.12"><model name="plain">
      <link name="base"/><link name="arm"><inertial><mass>3</mass></inertial></link>
      <joint name="wrist" type="revolute"><parent>base</parent><child>arm</child>
        <pose>0 0 0 1.5707963267948966 0 0</pose><axis/></joint>
      </model></sdf>"#;
    let robot = parse_sdf(s)?;
    let arm = robot.links.iter().find(|l| l.name == "arm").unwrap();
    assert_eq!(robot.links[0].mass.as_ref().unwrap().kg, 1.);
    let m = arm.mass.as_ref().unwrap();
    assert_eq!(m.kg, 3.);
    assert_eq!(m.tensor, glam::DMat3::IDENTITY);
    assert!((arm.joint.as_ref().unwrap().axis + glam::DVec3::Y).length() < 1e-12);
    Ok(())
}

#[test]
fn package_and_model_uri_share_collision_and_render_meshes() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let root = dir.path().join("arm");
    fs::create_dir_all(root.join("meshes"))?;
    fs::write(
        root.join("meshes/cover.obj"),
        "v 0 0 0\nv 1 0 0\nv 0 1 0\nv 0 0 1\nf 1 3 2\nf 1 2 4\nf 2 3 4\nf 3 1 4\n",
    )?;
    let mesh = "<mesh><uri>model://arm/meshes/cover.obj</uri><scale>0.1 0.2 0.3</scale></mesh>";
    let xml = ARM
        .replace("<box><size>0.6 0.13 0.08</size></box>", mesh)
        .replacen("model://", "package://", 1);
    let path = root.join("model.sdf");
    fs::write(&path, &xml)?;
    let pkg = import(
        &path,
        "Covered",
        &Options {
            strict: true,
            ..Default::default()
        },
    )?;
    assert!(
        pkg.report
            .findings
            .iter()
            .any(|f| f.code == "collision.convex")
    );
    assert!(pkg.source.contains("maxVertices=4,packedVertexCount=4"));
    assert_eq!(&pkg.glb[..4], b"glTF");
    Ok(())
}

#[test]
fn a_second_model_cannot_inject_commands_into_the_imported_robot() -> Result<()> {
    let xml = ARM.replace(
        "</sdf>",
        r#"<model name="other"><link name="root"/>
        <plugin filename="bad" name="other::Invalid"/></model></sdf>"#,
    );
    let robot = parse_sdf(&xml)?;
    assert!(
        robot
            .report
            .findings
            .iter()
            .any(|f| f.message.contains("only the first"))
    );
    assert!(!robot.report.findings.iter().any(|f| f.code == "sdf.plugin"));
    Ok(())
}
