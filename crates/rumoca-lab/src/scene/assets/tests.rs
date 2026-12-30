use super::SceneAsset;
use serde_json::{Value, json};
use std::{fs, path::Path};

pub(super) const BOAT: &str =
    "RumPakStd/Entities/PilothouseSloop/Resources/Visualization/sloop-hull.glb";
pub(super) const ACTOR: &str =
    "RumPakStd/Entities/Actor/Resources/Visualization/Momentum/Person.glb";
pub(super) const TILE: &str =
    "RumPakCities/Worlds/Indianapolis/Resources/Visualization/indy--1--1-far.glb";

pub(super) fn file(name: &str) -> Vec<u8> {
    fs::read(
        Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../modelica/packs")
            .join(name),
    )
    .unwrap()
}

fn scene(name: &str) -> SceneAsset {
    SceneAsset::new(file(name)).unwrap()
}

#[test]
fn boat_and_city() {
    let asset = scene(BOAT);
    let nodes = asset.metadata()["nodes"].as_array().unwrap();
    assert!(nodes.iter().any(|n| n["name"] == "Sloop hull"));
    let tile = scene(TILE);
    let model = tile.metadata();
    let instance = model["nodes"]
        .as_array()
        .unwrap()
        .iter()
        .find(|n| n.get("instances").is_some())
        .unwrap();
    let id = instance["instances"]["TRANSLATION"].as_u64().unwrap() as usize;
    assert_eq!(
        tile.values(id).unwrap().len(),
        3 * model["accessors"][id]["count"].as_u64().unwrap() as usize
    );
    assert!(model["images"][0]["uri"].is_string());
    assert!(tile.image(0).is_err());
}

#[test]
fn actor_weights_and_bind_matrices() {
    let actor = scene(ACTOR);
    let root = actor.metadata();
    let attributes = &root["meshes"][0]["primitives"][0]["attributes"];
    let weights = actor
        .values(attributes["WEIGHTS_0"].as_u64().unwrap() as usize)
        .unwrap();
    assert_eq!(weights.len(), 2461 * 4);
    for w in weights.chunks_exact(4) {
        assert!((w.iter().sum::<f32>() - 1.).abs() < 1e-6);
    }
    let skin = &root["skins"][0];
    let bind = actor
        .values(skin["inverseBindMatrices"].as_u64().unwrap() as usize)
        .unwrap();
    assert_eq!(bind.len(), 16 * skin["joints"].as_array().unwrap().len());
}

fn glb(root: &Value, bin: &[u8]) -> Vec<u8> {
    let mut data = serde_json::to_vec(root).unwrap();
    data.resize(data.len().next_multiple_of(4), 32);
    let mut bytes = b"glTF\x02\x00\x00\x00".to_vec();
    bytes.extend(((28 + data.len() + bin.len()) as u32).to_le_bytes());
    bytes.extend((data.len() as u32).to_le_bytes());
    bytes.extend(b"JSON");
    bytes.extend(data);
    bytes.extend((bin.len() as u32).to_le_bytes());
    bytes.extend(b"BIN\0");
    bytes.extend(bin);
    bytes
}

fn fixture() -> Value {
    json!({"asset":{"version":"2.0"},"nodes":[{"name":"fixture"}],"buffers":[{"byteLength":16}],
        "bufferViews":[{"buffer":0,"byteLength":16,"byteStride":8}],
        "accessors":[{"bufferView":0,"byteOffset":4,"componentType":5120,"count":2,"type":"VEC4","normalized":true}],
        "images":[{"bufferView":0,"mimeType":"image/webp"}],
        "textures":[{"extensions":{"EXT_texture_webp":{"source":0}}}],
        "materials":[{"pbrMetallicRoughness":{"baseColorTexture":{"index":0,"texCoord":1,
            "extensions":{"KHR_texture_transform":{"offset":[0.25,0.5]}}}}}]})
}

#[test]
fn strided_normalized_data_and_nested_defaults() {
    let bin = [
        0, 0, 0, 0, 128, 129, 0, 127, 255, 255, 255, 255, 127, 0, 129, 128,
    ];
    let asset = SceneAsset::new(glb(&fixture(), &bin)).unwrap();
    let root = asset.metadata();
    assert_eq!(root["nodes"][0]["rotation"], json!([0., 0., 0., 1.]));
    assert!(root["nodes"][0].get("matrix").is_none());
    let pbr = &root["materials"][0]["pbrMetallicRoughness"];
    assert_eq!(pbr["baseColorFactor"], json!([1., 1., 1., 1.]));
    let transform = &pbr["baseColorTexture"]["extensions"]["KHR_texture_transform"];
    assert_eq!(transform["texCoord"], 1);
    assert_eq!(transform["scale"], json!([1., 1.]));
    assert_eq!(root["textures"][0]["source"], 0);
    assert_eq!(asset.image(0).unwrap(), bin);
    assert_eq!(
        asset.values(0).unwrap(),
        [-1., -1., 0., 1., 1., 0., -1., -1.]
    );
    assert!(asset.values(1).is_err());
    assert!(asset.indices(0).is_err());
}

#[test]
fn malformed_scene_fails_at_load() {
    let mut broken = glb(&fixture(), &[0; 16]);
    broken[12..16].copy_from_slice(&u32::MAX.to_le_bytes());
    assert!(SceneAsset::new(broken).is_err());
    for (path, value) in [
        ("/bufferViews/0/byteLength", json!(15)),
        ("/accessors/0/count", json!(u32::MAX)),
        ("/textures/0/extensions/EXT_texture_webp/source", json!(1)),
        ("/nodes/0", json!({"children":[0]})),
        ("/nodes/0", json!({"children":[1]})),
        ("/nodes/0", json!({"rotation":[0,1,0]})),
        ("/accessors/0/byteOffset", json!(u64::MAX)),
        ("/accessors/0/componentType", json!(5130)),
    ] {
        let mut root = fixture();
        *root.pointer_mut(path).unwrap() = value;
        assert!(SceneAsset::new(glb(&root, &[0; 16])).is_err(), "{path}");
    }
}

#[test]
fn moving_joints_share_mesh_coordinates_and_preserve_inverse_bind() {
    use crate::scene::math::Matrix4;
    use glam::{DMat4, DVec3};
    let parent = DMat4::from_translation(DVec3::new(9., 50., -100.));
    let mesh = Matrix4::from(parent);
    let rest = DMat4::from_translation(DVec3::Y * 2.);
    let a = Matrix4::from(parent * rest);
    let b = Matrix4::from(parent * rest);
    let inverse = rest.inverse().as_mat4().to_cols_array().repeat(2);
    let mut skin = super::Skin::new(
        &mesh,
        &[1., 0., 0.],
        &[0., 1., 0.],
        &[0., 1., 0., 0.],
        &[0.25, 0.75, 0., 0.],
        &inverse,
        &[],
    )
    .unwrap();
    skin.bind(&a);
    skin.bind(&b);
    let mut p = [0.; 3];
    let mut n = [0.; 3];
    skin.deform(&mut p, &mut n).unwrap();
    assert_eq!(p, [1., 0., 0.]);
    assert_eq!(n, [0., 1., 0.]);
    b.set_raw(parent * DMat4::from_translation(DVec3::X * 4.) * rest);
    skin.deform(&mut p, &mut n).unwrap();
    assert_eq!(p, [4., 0., 0.]);
    let moved = DMat4::from_translation(DVec3::new(-6., 9., 12.));
    mesh.set_raw(moved);
    let pose = moved * DMat4::from_rotation_z(std::f64::consts::FRAC_PI_2) * rest;
    a.set_raw(pose);
    b.set_raw(pose);
    skin.deform(&mut p, &mut n).unwrap();
    assert!((p[1] - 1.).abs() < 1e-6 && p[0].abs() < 1e-6);
    assert!((n[0] + 1.).abs() < 1e-6 && n[1].abs() < 1e-6);
}

#[test]
fn missing_normals_follow_deformed_indexed_triangles() {
    use crate::scene::math::Matrix4;
    use glam::DMat4;
    let mesh = Matrix4::default();
    let joint = Matrix4::from(DMat4::from_rotation_x(std::f64::consts::FRAC_PI_2));
    let mut skin = super::Skin::new(
        &mesh,
        &[0., 0., 0., 1., 0., 0., 0., 1., 0.],
        &[],
        &[0.; 12],
        &[1.; 12],
        &[],
        &[0, 1, 2],
    )
    .unwrap();
    assert!(skin.deform(&mut [0.; 9], &mut [0.; 9]).is_err());
    skin.bind(&joint);
    let mut n = [0.; 9];
    skin.deform(&mut [0.; 9], &mut n).unwrap();
    for normal in n.chunks_exact(3) {
        assert!(normal[0].abs() < 1e-6 && (normal[1] + 1.).abs() < 1e-6 && normal[2].abs() < 1e-6);
    }
    skin.deform(&mut [0.; 9], &mut []).unwrap();
}

#[test]
fn normals_are_transformed_as_covectors_under_nonuniform_scale() {
    use crate::scene::math::Matrix4;
    use glam::{DMat4, DVec3};
    let root = Matrix4::default();
    let joint = Matrix4::from(DMat4::from_scale(DVec3::new(2., 1., 1.)));
    let mut skin = super::Skin::new(
        &root,
        &[1., -1., 0.],
        &[1., 1., 0.],
        &[0.; 4],
        &[1., 0., 0., 0.],
        &[],
        &[],
    )
    .unwrap();
    skin.bind(&joint);
    let mut p = [0.; 3];
    let mut n = [0.; 3];
    skin.deform(&mut p, &mut n).unwrap();
    assert_eq!(p, [2., -1., 0.]);
    assert!((n[0] * 2. - n[1]).abs() < 1e-6 && (n[0] * n[0] + n[1] * n[1] - 1.).abs() < 1e-6);
}
