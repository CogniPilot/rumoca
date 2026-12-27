//! Shared launch bindings for resident collision frames and the NXN candidate queue.

use super::{Arg, BODIES, Buffers, Kernel, WORD, kernel, warp_abi};

pub(crate) const GEOMETRIES: usize = 66;
pub(crate) const PAIRS: usize = 1799;
pub(crate) const BLOCK: u32 = 128;
pub(crate) const PER_WORLD_CAPACITY: usize = 96;

pub(crate) fn geometry(buffers: &Buffers) -> Kernel {
    let arguments = [
        "geom_bodyid",
        "geom_pos",
        "geom_quat",
        "xpos",
        "xquat",
        "geom_xpos",
        "geom_xquat",
    ]
    .map(|field| Arg::Address(buffers[field]))
    .into_iter()
    .chain([
        Arg::Unsigned(GEOMETRIES as u32),
        Arg::Unsigned(BODIES as u32),
    ])
    .collect();
    kernel(
        buffers.worlds,
        "geometry",
        "SonicResidentGeometryFrame",
        GEOMETRIES,
        arguments,
    )
}

pub(crate) fn broadphase(
    buffers: &Buffers,
    symbol: &'static str,
    grid: u32,
    capacity: usize,
) -> Kernel {
    let tensor =
        |field, width, shape: &[usize]| warp_abi::contiguous(buffers[field], width * WORD, shape);
    let unused = || warp_abi::contiguous(0, WORD, &[]);
    let worlds = buffers.worlds;
    let arguments = vec![
        warp_abi::domain(&[worlds, PAIRS], 1),
        tensor("geom_type", 1, &[GEOMETRIES]),
        unused(),
        unused(),
        tensor("geom_aabb", 3, &[1, GEOMETRIES, 2]),
        tensor("geom_rbound", 1, &[1, GEOMETRIES]),
        tensor("geom_margin", 1, &[1, GEOMETRIES]),
        tensor("geom_gap", 1, &[1, GEOMETRIES]),
        unused(),
        unused(),
        tensor("nxn_geom_pair_filtered", 2, &[PAIRS]),
        tensor("nxn_pairid_filtered", 2, &[PAIRS]),
        tensor("geom_xpos", 3, &[worlds, GEOMETRIES]),
        tensor("geom_xquat", 4, &[worlds, GEOMETRIES]),
        unused(),
        Arg::Unsigned(capacity as u32),
        unused(),
        unused(),
        tensor("ncollision", 1, &[1]),
        tensor("collision_pair", 2, &[capacity]),
        tensor("collision_pairid", 2, &[capacity]),
        tensor("collision_worldid", 1, &[capacity]),
    ];
    Kernel {
        module: "broadphase",
        symbol,
        independent_rows: None,
        grid,
        block: BLOCK,
        shared_bytes: 0,
        arguments,
    }
}
