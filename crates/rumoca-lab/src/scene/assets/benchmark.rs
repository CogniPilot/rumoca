//! Checked glTF 2.0 reads on the same in-memory files. The oracle runs before
//! the timing loop, so a faster reader cannot win by omitting an attribute.
use super::{
    SceneAsset,
    tests::{ACTOR, BOAT, TILE, file},
};
use gltf::mesh::util::ReadColors;
#[cfg(feature = "glb-benchmark")]
use std::{
    fs,
    hint::black_box,
    path::{Path, PathBuf},
    process::Command,
    time::Instant,
};

const U8: &str = "RumPakStd/Entities/Humpback/Resources/Visualization/Humpback.glb";
const U16: &str = "RumPakStd/Worlds/Farm/Resources/Visualization/Farm.glb";
#[cfg(feature = "glb-benchmark")]
const HOBIE: &str = "RumPakStd/Entities/Hobie16/Resources/Visualization/hobie-rigged.glb";
#[cfg(feature = "glb-benchmark")]
const SLOOP: &str =
    "RumPakStd/Entities/PilothouseSloop/Resources/Visualization/PilothouseSloop.glb";

#[derive(Default)]
struct Primitive {
    positions: Vec<f32>,
    normals: Vec<f32>,
    uv: Vec<f32>,
    colors: Vec<f32>,
    indices: Vec<u32>,
}

struct Model {
    nodes: usize,
    materials: usize,
    images: usize,
    skins: usize,
    parts: Vec<Primitive>,
}

fn rumoca(input: &[u8]) -> Model {
    let asset = SceneAsset::new(input.to_owned()).unwrap();
    let doc = asset.metadata();
    let mut parts = Vec::new();
    for mesh in doc["meshes"].as_array().unwrap() {
        for p in mesh["primitives"].as_array().unwrap() {
            let values = |field: &str| {
                p["attributes"][field]
                    .as_u64()
                    .map(|index| asset.values(index as usize).unwrap())
                    .unwrap_or_default()
            };
            parts.push(Primitive {
                positions: values("POSITION"),
                normals: values("NORMAL"),
                uv: values("TEXCOORD_0"),
                colors: values("COLOR_0"),
                indices: p["indices"]
                    .as_u64()
                    .map(|i| asset.indices(i as usize).unwrap())
                    .unwrap_or_default(),
            });
        }
    }
    let count = |field: &str| doc[field].as_array().unwrap().len();
    Model {
        nodes: count("nodes"),
        materials: count("materials"),
        images: count("images"),
        skins: count("skins"),
        parts,
    }
}

fn reference(input: &[u8]) -> Model {
    let root = gltf::Gltf::from_slice(input).unwrap();
    let mut parts = Vec::new();
    for m in root.meshes() {
        for p in m.primitives() {
            let reader = p.reader(|_| root.blob.as_deref());
            let colors = match reader.read_colors(0) {
                Some(
                    c @ (ReadColors::RgbF32(_) | ReadColors::RgbU8(_) | ReadColors::RgbU16(_)),
                ) => c.into_rgb_f32().collect::<Vec<_>>().into_flattened(),
                Some(c) => c.into_rgba_f32().collect::<Vec<_>>().into_flattened(),
                None => Vec::new(),
            };
            parts.push(Primitive {
                positions: reader
                    .read_positions()
                    .unwrap()
                    .collect::<Vec<_>>()
                    .into_flattened(),
                normals: reader
                    .read_normals()
                    .map(|n| n.collect::<Vec<_>>().into_flattened())
                    .unwrap_or_default(),
                uv: reader
                    .read_tex_coords(0)
                    .map(|u| u.into_f32().collect::<Vec<_>>().into_flattened())
                    .unwrap_or_default(),
                colors,
                indices: reader
                    .read_indices()
                    .map(|i| i.into_u32().collect())
                    .unwrap_or_default(),
            });
        }
    }
    Model {
        nodes: root.nodes().count(),
        materials: root.materials().count(),
        images: root.images().count(),
        skins: root.skins().count(),
        parts,
    }
}

fn compare(input: &[u8]) -> usize {
    let actual = rumoca(input);
    let expected = reference(input);
    assert_eq!(actual.nodes, expected.nodes);
    assert_eq!(actual.materials, expected.materials);
    assert_eq!(actual.images, expected.images);
    assert_eq!(actual.skins, expected.skins);
    assert_eq!(actual.parts.len(), expected.parts.len());
    let mut vertices = 0;
    for (a, b) in actual.parts.iter().zip(&expected.parts) {
        assert!(a.positions == b.positions);
        assert!(a.normals == b.normals);
        assert!(a.uv == b.uv);
        assert!(a.indices == b.indices);
        assert_eq!(a.colors.len(), b.colors.len());
        assert!(
            a.colors
                .iter()
                .zip(&b.colors)
                .all(|(x, y)| (x - y).abs() <= f32::EPSILON)
        );
        vertices += a.positions.len() / 3;
    }
    vertices
}

#[test]
fn agrees_with_gltf_on_float_and_normalized_integer_streams() {
    for name in [BOAT, ACTOR, TILE, U8, U16] {
        let input = file(name);
        assert!(compare(&input) > 0);
        if matches!(name, U8 | U16) {
            let asset = SceneAsset::new(input).unwrap();
            let doc = asset.metadata();
            let expected = if name == U8 { 5121 } else { 5123 };
            assert!(
                doc["meshes"]
                    .as_array()
                    .unwrap()
                    .iter()
                    .flat_map(|m| m["primitives"].as_array().unwrap())
                    .filter_map(|p| p["attributes"]["COLOR_0"].as_u64())
                    .map(|i| &doc["accessors"][i as usize])
                    .any(|a| a["componentType"] == expected && a["normalized"] == true)
            );
        }
    }
}

#[cfg(feature = "glb-benchmark")]
fn measure(bytes: &[u8], read: fn(&[u8]) -> Model, n: usize) -> f64 {
    let start = Instant::now();
    for _ in 0..n {
        black_box(read(black_box(bytes)));
    }
    start.elapsed().as_secs_f64() * 1000. / n as f64
}

// Only the published benchmark needs the Blender exports. Build them before
// timing so the measurements use the same inputs as the original comparison.
#[cfg(feature = "glb-benchmark")]
fn benchmark_scenes() -> PathBuf {
    let mut command = Command::new(env!("CARGO"));
    command
        .current_dir(Path::new(env!("CARGO_MANIFEST_DIR")).join("../.."))
        .args(["run", "--locked", "-p", "rumoca-lab-codegen", "--"]);
    let dir = Path::new(env!("OUT_DIR")).join("benchmark");
    let status = command
        .args(["--meshes-only", "--output"])
        .arg(&dir)
        .status()
        .unwrap();
    assert!(status.success(), "Generating the benchmark scenes failed");
    dir.join("modelica/packs")
}

#[cfg(feature = "glb-benchmark")]
#[test]
fn read_glb() {
    let scenes = benchmark_scenes();
    for name in [HOBIE, ACTOR, TILE, U8, SLOOP] {
        let bytes = match name {
            HOBIE | SLOOP => fs::read(scenes.join(name)).unwrap(),
            _ => file(name),
        };
        let vertices = compare(&bytes);
        let n = (8_000_000 / bytes.len()).clamp(2, 32);
        let mut lab = [0.; 9];
        let mut other = [0.; 9];
        for i in 0..lab.len() {
            if i % 2 == 0 {
                lab[i] = measure(&bytes, rumoca, n);
                other[i] = measure(&bytes, reference, n);
            } else {
                other[i] = measure(&bytes, reference, n);
                lab[i] = measure(&bytes, rumoca, n);
            }
        }
        lab.sort_by(f64::total_cmp);
        other.sort_by(f64::total_cmp);
        println!(
            "{}: {} bytes, {vertices} vertices, {n} reads/batch, Rumoca {:.3} ms, gltf {:.3} ms",
            name.rsplit('/').next().unwrap(),
            bytes.len(),
            lab[4],
            other[4]
        );
    }
}
