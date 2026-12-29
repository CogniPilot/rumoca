// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use anyhow::Result;
use rumoca_import_mjcf::{import, import_with_visuals};
use rumoca_import_robot::package::Options;
use std::fs;

const ARM: &str = include_str!("fixtures/arm.xml");
const TETRAHEDRON: &str =
    "v 0 0 0\nv 1 0 0\nv 0 1 0\nv 0 0 1\nf 1 3 2\nf 1 2 4\nf 2 3 4\nf 3 1 4\n";

#[test]
fn independent_mesh_roots_for_physics_and_visuals() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let visuals = dir.path().join("visuals");
    fs::create_dir(&visuals)?;
    let xml = ARM
        .replace(
            "<worldbody>",
            r#"<asset><mesh file="link.obj"/></asset><worldbody>"#,
        )
        .replace(r#"class="orange"/>"#, r#"type="mesh" mesh="link"/>"#);
    let primary = dir.path().join("arm.xml");
    let secondary = visuals.join("arm.xml");
    fs::write(&primary, &xml)?;
    fs::write(&secondary, &xml)?;
    let hull = dir.path().join("link.obj");
    fs::write(&hull, TETRAHEDRON)?;
    fs::write(
        visuals.join("link.obj"),
        TETRAHEDRON.replace("1 0 0", "2 0 0"),
    )?;
    let options = Options {
        strict: true,
        ..Default::default()
    };
    let physics = import(&primary, "Arm", &options)?;
    let appearance = import(&secondary, "Arm", &options)?;
    let result = import_with_visuals(&primary, "Arm", &options, Some(&secondary))?;
    assert_ne!(physics.glb, appearance.glb);
    assert_ne!(physics.source, appearance.source);
    assert_eq!(result.glb, appearance.glb);
    assert_eq!(result.source, physics.source);
    fs::remove_file(hull)?;
    assert!(import_with_visuals(&primary, "Arm", &options, Some(&secondary)).is_err());
    Ok(())
}

#[test]
fn includes_and_meshdir_feed_the_same_scaled_visual_and_collision() -> Result<()> {
    let dir = tempfile::tempdir()?;
    fs::create_dir(dir.path().join("parts"))?;
    fs::write(dir.path().join("parts/part.obj"), TETRAHEDRON)?;
    fs::write(
        dir.path().join("assets.xml"),
        r#"<mujocoinclude>
      <asset><mesh file="part.obj" scale="0.1 0.2 0.3"/></asset></mujocoinclude>"#,
    )?;
    let xml = ARM
        .replace(
            r#"<compiler angle="radian"/>"#,
            r#"<compiler angle="radian" meshdir="parts"/>
        <include file="assets.xml"/>"#,
        )
        .replace(r#"class="orange"/>"#, r#"type="mesh" mesh="part"/>"#);
    let path = dir.path().join("arm.xml");
    fs::write(&path, xml)?;
    let options = Options {
        strict: true,
        ..Default::default()
    };
    let pkg = import(&path, "Arm", &options)?;
    assert!(
        pkg.source
            .contains("shapes=1,pairs=0,maxVertices=4,packedVertexCount=4")
    );
    assert_eq!(&pkg.glb[..4], b"glTF");
    assert_eq!(&pkg.thumbnail[8..12], b"WEBP");
    assert!(
        pkg.report
            .findings
            .iter()
            .any(|e| e.code == "collision.convex")
    );
    fs::remove_file(dir.path().join("parts/part.obj"))?;
    assert!(import(&path, "Arm", &options).is_err());
    let partial = import(&path, "Arm", &Options::default())?;
    assert!(
        partial
            .report
            .findings
            .iter()
            .any(|e| e.code == "collision.invalid")
    );
    assert!(
        partial
            .report
            .findings
            .iter()
            .any(|e| e.code == "visual.asset")
    );
    assert!(partial.source.contains("joints=1,"));
    Ok(())
}

#[test]
fn failed_includes_keep_other_bodies_and_require_explicit_external_roots() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let src = dir.path().join("model");
    fs::create_dir(&src)?;
    let path = src.join("arm.xml");
    let external = dir.path().join("defaults.xml");
    fs::write(
        external,
        "<mujocoinclude><option timestep=\"0.001\"/></mujocoinclude>",
    )?;
    let xml = ARM.replace(
        "</mujoco>",
        r#"<include file="../defaults.xml"/><include file="arm.xml"/></mujoco>"#,
    );
    fs::write(&path, xml)?;
    let partial = import(&path, "Arm", &Options::default())?;
    assert_eq!(
        partial
            .report
            .findings
            .iter()
            .filter(|f| f.code == "mjcf.include")
            .count(),
        2
    );
    assert!(partial.report.has_errors());
    assert!(partial.source.contains("joints=1,"));
    let options = Options {
        strict: true,
        asset_root: vec![dir.path().to_owned()],
        ..Default::default()
    };
    assert!(import(&path, "Arm", &options).is_err());
    fs::write(
        &path,
        ARM.replace("</mujoco>", r#"<include file="../defaults.xml"/></mujoco>"#),
    )?;
    assert!(import(&path, "Arm", &options)?.report.complete());
    Ok(())
}

#[test]
fn supplementary_geometry_diagnostics_survive_a_merge() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let src = dir.path().join("arm.xml");
    let other = dir.path().join("preview.xml");
    fs::write(&src, ARM)?;
    fs::write(
        &other,
        ARM.replace(r#"class="orange"/>"#, r#"type="mesh" mesh="missing"/>"#),
    )?;
    let pkg = import_with_visuals(&src, "Arm", &Options::default(), Some(&other))?;
    assert!(pkg.report.findings.iter().any(|f| f.code == "mjcf.geom"));
    assert!(pkg.source.contains("shapes=1,pairs=0"));
    Ok(())
}

#[test]
fn ordered_measurements_share_their_site_after_pivot_relocation() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let src = dir.path().join("arm.xml");
    let xml=ARM.replace("<joint name=",r#"<site name="imu" pos="0 0 0.05"/><joint name="#)
        .replace("</mujoco>",r#"<sensor><gyro name="rate" site="imu"/><accelerometer name="force" site="imu"/></sensor></mujoco>"#);
    fs::write(&src, xml)?;
    let pkg = import(
        &src,
        "Arm",
        &Options {
            strict: true,
            ..Default::default()
        },
    )?;
    let c = &pkg.report.sensor_channels;
    assert_eq!(c.len(), 2);
    assert_eq!((&*c[0].name, c[0].first, c[0].width), ("rate", 1, 3));
    assert_eq!((&*c[1].name, c[1].first, c[1].width), ("force", 4, 3));
    assert!(pkg.source.contains("imuCount=1"));
    assert!(pkg.source.contains("imuOffset={{0.25,0.0,0.05}}"));
    let (ports, internal) = pkg
        .source
        .split_once("  protected\n")
        .expect("robot internals");
    assert!(ports.contains("input Real command[1]"));
    assert!(ports.contains("output Real sensorData[6]"));
    assert!(internal.contains("Robotics.JointDrive drive1("));
    assert!(internal.contains("Robotics.TreeSensors sensors("));
    Ok(())
}
