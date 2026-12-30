//! Procedural camera housings, lidar and laboratory scenery for RumPakStd.
mod devices;
mod mesh;
mod mic;

use mesh::Mesh;
use std::{io, path::Path};

const SLAB: u32 = 0x9ba4aa;
const STEEL: u32 = 0x34435b;
const RAIL: u32 = 0xe3b951;

fn tunnel() -> Mesh {
    let mut m = Mesh::default();
    m.block(SLAB, [0., -0.13, 0.], [20., 0.25, 11.]);
    for side in [-1., 1.] {
        m.block(STEEL, [-7., 1.75, side * 3.6], [4., 3.5, 0.2]);
        m.block(RAIL, [-4.95, 1.75, side * 3.6], [0.11, 3.5, 0.2]);
        m.block(0xffffff, [0., 0., side * 3.5], [10., 0.012, 0.04]);
    }
    m.block(STEEL, [-7., 3.6, 0.], [4., 0.2, 7.4]);
    m.block(0x161b20, [-9., 1.75, 0.], [0.2, 3.5, 7.]);
    for i in -14..=14 {
        m.block(0x667382, [-5.5, 1.75, i as f32 * 0.25], [0.35, 3.5, 0.014]);
    }
    for i in 1..14 {
        m.block(0x667382, [-5.51, i as f32 * 0.25, 0.], [0.36, 0.016, 7.]);
    }
    m
}

fn basin() -> Mesh {
    let mut m = Mesh::default();
    for side in [-1., 1.] {
        m.block(SLAB, [15., 0., side * 10.8], [44., 1.4, 2.]);
        m.block(RAIL, [15., 0.705, side * 9.89], [44., 0.02, 0.17]);
        m.block(STEEL, [15., 1.55, side * 10.25], [44., 0.08, 0.08]);
        m.block(SLAB, [-4.15, 0., side * 4.25], [1.66, 1.4, 3.66]);
        for j in -3..=18 {
            m.block(
                STEEL,
                [2. * j as f32, 1.1, side * 10.25],
                [0.08, 0.88, 0.08],
            );
        }
    }
    m.block(SLAB, [-5.95, 0., 0.], [2., 1.4, 19.6]);
    m.block(SLAB, [35.6, 0., 0.], [2., 1.4, 19.6]);
    for j in -14..=14 {
        m.block(0x38649a, [34.42, 0., j as f32 * 0.675], [0.36, 2., 0.65]);
    }
    m
}

const MIC: &str = "Entities/BoschMicFusion9000/Resources/Visualization/BoschMicFusion9000.glb";
const DEPTH_CAMERA_415: &str = "Entities/RealSenseD415/Resources/Visualization/RealSenseD415.glb";
const DEPTH_CAMERA_435: &str = "Entities/RealSenseD435/Resources/Visualization/RealSenseD435.glb";
const DEPTH_CAMERA_457: &str = "Entities/RealSenseD457/Resources/Visualization/RealSenseD457.glb";
const LIVOX: &str = "Entities/LivoxMid360/Resources/Visualization/LivoxMid360.glb";
const TUNNEL: &str =
    "Worlds/AucklandTwistedWindTunnel/Resources/Visualization/AucklandTwistedWindTunnel.glb";
const BASIN: &str = "Worlds/IihrWaveBasin/Resources/Visualization/IihrWaveBasin.glb";

pub(crate) const OUTPUTS: &[&str] = &[
    MIC,
    DEPTH_CAMERA_415,
    DEPTH_CAMERA_435,
    DEPTH_CAMERA_457,
    LIVOX,
    TUNNEL,
    BASIN,
];

/// Export the pack-relative paths into a fresh staging directory.
pub(crate) fn save(destination: &Path) -> io::Result<()> {
    mic::save(&destination.join(MIC))?;
    for (path, mesh) in [
        (
            DEPTH_CAMERA_415,
            devices::depth_camera([99., 23., 20.], 55.),
        ),
        (
            DEPTH_CAMERA_435,
            devices::depth_camera([90., 25., 25.], 50.),
        ),
        (
            DEPTH_CAMERA_457,
            devices::depth_camera([124., 29., 36.], 95.),
        ),
        (LIVOX, devices::lidar()),
    ] {
        mesh.save(&destination.join(path), 0.001)?;
    }
    tunnel().save(&destination.join(TUNNEL), 1.)?;
    basin().save(&destination.join(BASIN), 1.)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::Value;
    use std::fs;

    fn document(path: &Path) -> Value {
        let file = fs::read(path).unwrap();
        let word = |i: usize| u32::from_le_bytes(file[i..i + 4].try_into().unwrap()) as usize;
        assert_eq!(&file[..4], b"glTF");
        assert_eq!(word(4), 2);
        assert_eq!(word(8), file.len());
        let end = 20 + word(12);
        assert_eq!(&file[16..20], b"JSON");
        let data: Value = serde_json::from_slice(&file[20..end]).unwrap();
        assert_eq!(&file[end + 4..end + 8], b"BIN\0");
        assert_eq!(word(end), file.len() - end - 8);
        assert_eq!(data["buffers"][0]["byteLength"], word(end));
        data
    }

    #[test]
    fn all_meshes_ship_with_their_original_pivots() {
        let stage = tempfile::tempdir().unwrap();
        save(stage.path()).unwrap();
        for &name in OUTPUTS {
            let data = document(&stage.path().join(name));
            let nodes = data["nodes"].as_array().unwrap();
            let count = if name == MIC { 3 } else { 1 };
            assert_eq!(nodes.len(), count, "{name}");
            assert_eq!(data["meshes"].as_array().unwrap().len(), count);
            if name == MIC {
                assert_eq!(nodes[0]["name"], "Mount");
                assert_eq!(nodes[0]["children"][0], 1);
                assert_eq!(nodes[1]["name"], "Pan");
                assert_eq!(nodes[1]["children"][0], 2);
                assert_eq!(nodes[2]["name"], "Tilt");
                let pan = nodes[1]["translation"][1].as_f64().unwrap();
                let tilt = nodes[2]["translation"][1].as_f64().unwrap();
                assert!((pan - 0.137).abs() < 1e-6);
                assert!((pan + tilt - 0.314).abs() < 1e-6);
            }
        }
    }

    #[test]
    fn staging_preserves_an_existing_file() {
        let stage = tempfile::tempdir().unwrap();
        let path = stage.path().join(MIC);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(&path, b"work in progress").unwrap();
        assert_eq!(
            save(stage.path()).unwrap_err().kind(),
            io::ErrorKind::AlreadyExists
        );
        assert_eq!(fs::read(path).unwrap(), b"work in progress");
    }
}
