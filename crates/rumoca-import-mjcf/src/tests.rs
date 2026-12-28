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

fn link_shells(source: &str) -> Result<Value> {
    let profile = serde_json::from_value(json!({
        "source": "Robot",
        "link_shells": {
            "class": "collision",
            "boxes": ["upper"],
            "rounded_cylinders": ["lower"]
        }
    }))?;
    let doc = Document::parse(source)?;
    let root = doc.root_element();
    let mut tree = Tree::read(root)?;
    scene::build(root, &mut tree, &profile, "test", false)?;
    Ok(tree.data)
}

#[test]
fn shell_axes_and_link_indices_follow_the_floating_tree() {
    let box_geom = r#"<geom class="collision" type="box" size=".1 .2 .3" pos=".05 0 0"/>"#;
    let finger = r#"<geom class="collision" type="cylinder" size=".007 .017" quat=".5 .5 .5 .5"/>"#;
    let source = ARM
        .replace("<site", &format!("{box_geom}<site"))
        .replace("<geom name", &format!("{finger}<geom name"));
    let data = link_shells(&source).unwrap();
    assert_eq!(data["shellBody"], json!([2, 3]));
    assert_eq!(data["shellBox"], json!([true, false]));
    assert_eq!(data["shellR"][0], json!([0.05, 0., 0.]));
    assert_eq!(data["shellT"][1][0], json!([1., 0., 0.]));
    assert_eq!(data["shellSize"][0], json!([0.1, 0.2, 0.3]));
    assert!((data["shellSize"][1][1].as_f64().unwrap() - 0.010).abs() < 1e-12);
    assert!(link_shells(&source.replace(finger, "")).is_err());
    assert!(link_shells(&source.replace(finger, &finger.repeat(2))).is_err());
    assert!(link_shells(&source.replace(".007 .017", ".007 .004")).is_err());
    assert!(
        link_shells(&source.replace("size=\".007", "fromto=\"0 0 0 0 0 1\" size=\".007")).is_err()
    );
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

#[test]
fn exports_the_hinged_arm_in_its_initial_pose() -> Result<()> {
    let dir = std::env::temp_dir().join(format!("rumoca-arm-preview-{}", std::process::id()));
    fs::create_dir(&dir)?;
    let mut stl = vec![0; 80];
    stl.extend(1u32.to_le_bytes());
    stl.extend(
        [0f32, 0., 1., 0., 0., 0., 1., 0., 0., 0., 1., 0.]
            .iter()
            .flat_map(|n| n.to_le_bytes()),
    );
    stl.extend([0; 2]);
    fs::write(dir.join("sensor.stl"), &stl)?;
    let source = ARM
        .replace(
            "</mujoco>",
            r#"<keyframe><key qpos="4 5 6 1 0 0 0 0.5 0"/></keyframe></mujoco>"#,
        )
        .replace(
            "<asset>",
            r#"<asset><material name="blue" rgba="0.2 0.3 1 1"/>"#,
        )
        .replace(r#"mesh="scanner""#, r#"mesh="scanner" material="blue""#);
    let doc = Document::parse(&source)?;
    let root = doc.root_element();
    let tree = Tree::read(root)?;
    let bytes = preview::bake(root, &tree, &dir)?;
    assert_eq!(bytes, preview::bake(root, &tree, &dir)?);
    fs::write(dir.join("sensor.stl"), &stl[..132])?;
    assert!(preview::bake(root, &tree, &dir).is_err());
    fs::remove_file(dir.join("sensor.stl"))?;
    fs::remove_dir(dir)?;
    assert_eq!(&bytes[0..8], b"glTF\x02\0\0\0");
    let u32_at =
        |offset: usize| u32::from_le_bytes(bytes[offset..offset + 4].try_into().unwrap()) as usize;
    assert_eq!(u32_at(8), bytes.len());
    let end = 20 + u32_at(12);
    assert_eq!(&bytes[16..20], b"JSON");
    assert_eq!(&bytes[end + 4..end + 8], b"BIN\0");
    assert_eq!(end + 8 + u32_at(end), bytes.len());
    let glb: Value = serde_json::from_slice(&bytes[20..end])?;
    assert_eq!(glb["nodes"][1]["translation"], json!([4., 5., 6.]));
    assert_eq!(glb["nodes"][2]["translation"], json!([0., 1., 0.]));
    let qx = glb["nodes"][2]["rotation"][0].as_f64().unwrap();
    assert!((qx - 0.25_f64.sin()).abs() < 1e-12);
    assert_eq!(glb["nodes"][3]["children"], json!([4]));
    assert_eq!(glb["nodes"][4]["mesh"], 0);
    assert_eq!(glb["accessors"][0]["max"], json!([1., 1., 0.]));
    assert_eq!(
        glb["materials"][0]["pbrMetallicRoughness"]["baseColorFactor"],
        json!([0.2, 0.3, 1., 1.])
    );
    Ok(())
}
