//! Build the shared static samples with cargo run --example catalog-assets.
//! Sensor housings and lab scenery are visual aids. Physics lives in the pack.
mod devices;
mod mesh;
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

fn main() -> io::Result<()> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../modelica/packs/RumPakStd");
    for (id, mesh) in [
        ("RealSenseD415", devices::depth_camera([99., 23., 20.], 55.)),
        ("RealSenseD435", devices::depth_camera([90., 25., 25.], 50.)),
        (
            "RealSenseD457",
            devices::depth_camera([124., 29., 36.], 95.),
        ),
        ("LivoxMid360", devices::lidar()),
        ("BoschMicFusion9000", devices::turret()),
    ] {
        mesh.save(
            &root.join(format!("Entities/{id}/Resources/Visualization/{id}.glb")),
            0.001,
        )?;
    }
    for (id, mesh) in [
        ("AucklandTwistedWindTunnel", tunnel()),
        ("IihrWaveBasin", basin()),
    ] {
        mesh.save(
            &root.join(format!("Worlds/{id}/Resources/Visualization/{id}.glb")),
            1.,
        )?;
    }
    Ok(())
}
