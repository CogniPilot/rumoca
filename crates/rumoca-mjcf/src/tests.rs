// SPDX-License-Identifier: Apache-2.0
use super::*;

const ARM: &str = r#"<mujoco>
  <compiler angle="radian"/>
  <asset><mesh name="scanner" file="sensor.stl"/></asset>
  <worldbody>
    <body name="base" pos="1 2 3">
      <freejoint/>
      <inertial mass="2" pos="1 0 0" diaginertia="3 4 5"/>
      <body name="upper" pos="0 1 0">
        <inertial mass="1" diaginertia="1 1 1"/>
        <joint name="shoulder" axis="2 0 0" range="-1 1"/>
        <site name="accel"/>
        <body name="lower">
          <inertial mass="1" diaginertia="1 1 1"/>
          <joint name="elbow" range="-0.5 1.5"/>
          <geom name="tip" type="sphere" size=".02"/>
          <geom type="mesh" mesh="scanner"/>
        </body>
      </body>
    </body>
  </worldbody>
</mujoco>"#;

fn import(source: &str, profile: Profile) -> Result<(Value, Value)> {
    let doc = Document::parse(source)?;
    let root = doc.root_element();
    let mut tree = Tree::read(root)?;
    let scene = scene::build(root, &mut tree, &profile, "test", true)?;
    Ok((tree.data, scene))
}

#[test]
fn a_generic_floating_arm_exports_an_independent_tree_and_manifest() {
    let (data, scene) = import(ARM, Profile::default()).unwrap();
    assert_eq!(data["parent"], json!([0, 1, 2]));
    assert_eq!(data["axis"], json!([[1., 0., 0.], [0., 0., 1.]]));
    assert_eq!(data["inertia"][0][1][1], 6.);
    assert_eq!(
        data["initialPosition"],
        json!([1., 2., 3., 1., 0., 0., 0., 0., 0.])
    );
    assert_eq!(data["entries"], 36);
    assert_eq!(data["sphereBody"], json!([3]));
    assert_eq!(scene["visuals"][0]["mesh"], "meshes/sensor.stl");
    let source = modelica("Arm", &Profile::default(), &data, "test").unwrap();
    assert!(source.contains("extends Rumoca.MultiBodyLie.FloatingTree("));
    assert!(!source.contains("RumPakStd"));
}

fn equality(rows: &str) -> String {
    ARM.replace(
        "</mujoco>",
        &format!("<equality>{rows}</equality></mujoco>"),
    )
}

#[test]
fn dependent_limits_and_inertia_use_the_reduced_coordinate() {
    let xml = equality(r#"<joint joint1="elbow" joint2="shoulder" polycoef="0.5 -2 0 0 0"/>"#);
    let (data, _) = import(&xml, Profile::default()).unwrap();
    assert_eq!(data["joints"], 1);
    assert_eq!(data["coordinate"], json!([1, 2, 3, 4, 5, 6, 7, 7]));
    assert_eq!(data["jointRange"], json!([[-0.5, 0.5]]));
    assert_eq!(data["multiplier"][7], -2.);
    assert_eq!(data["angleOffset"][1], 0.5);
    assert_eq!(data["entries"], 28);
    assert_eq!(data["physicalEntries"], 36);
    assert_eq!(data["multiplicity"][34], 2.);
}

#[test]
fn only_present_mounts_are_bound() {
    let profile = Profile {
        source: Some("Robot".into()),
        imu_sites: vec!["accel".into()],
        optics: BTreeMap::from([
            ("scanner".into(), ["head".into(), "lidar".into()]),
            ("missing".into(), ["wrist".into(), "rgbd".into()]),
        ]),
        lidar: Some("head".into()),
        ..Default::default()
    };
    let (data, scene) = import(ARM, profile).unwrap();
    assert_eq!(data["imuBody"], json!([2]));
    assert_eq!(data["opticalBody"], json!([3]));
    assert_eq!(data["lidarIndex"], 1);
    assert_eq!(scene["sensors"].as_array().unwrap().len(), 2);
}

#[test]
fn rejects_ambiguous_and_unsupported_rigs() {
    for (source, why) in [
        (ARM.replace("radian", "degree"), "radian"),
        (ARM.replace("lower", "upper"), "duplicate body"),
        (ARM.replace("elbow", "shoulder"), "duplicate hinge"),
        (ARM.replace("size=\".02\"", "size=\"NaN\""), "non-finite"),
        (
            ARM.replace("<worldbody>", "<default><joint/></default><worldbody>"),
            "defaults",
        ),
        (
            ARM.replace("sensor.stl", "../sensor.stl"),
            "mesh frame or path",
        ),
        (
            equality(
                r#"<joint joint1="elbow" joint2="shoulder"/><joint joint1="shoulder" joint2="elbow"/>"#,
            ),
            "cyclic",
        ),
    ] {
        let err = import(&source, Profile::default()).unwrap_err();
        assert!(err.to_string().contains(why), "{err}");
    }
}
