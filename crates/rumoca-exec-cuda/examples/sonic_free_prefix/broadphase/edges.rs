//! Replay Binary32 witnesses at the plane and oriented-box acceptance thresholds.

use super::{BLOCK, Record, WARP_ENTRY, download_queue};
use crate::{Arg, Buffers, Result, WORD, upload_initial_buffer, warp_abi};
use rumoca_exec_cuda::{
    CUdeviceptr, CUfunction, CUstream, CudaDriver, CudaGraphStage, CudaKernelStage,
};
use std::path::Path;

const STEPS_EITHER_SIDE: i32 = 8;
const WORLDS: usize = (2 * STEPS_EITHER_SIDE + 1) as usize;
const GEOMS: usize = 2;

struct Witness {
    name: &'static str,
    radii: [f32; GEOMS],
    order: [u32; GEOMS],
    explicit: bool,
    // Literal Binary32 poses for previously divergent cutoff decisions.
    positions: [[u32; 3]; GEOMS],
    rotations: [[u32; 4]; GEOMS],
    box_centers: [[f32; 3]; GEOMS],
}

const WITNESSES: &[Witness] = &[
    Witness {
        name: "plane first",
        radii: [0.0, 1.7],
        order: [0, 1],
        explicit: false,
        positions: [[0; 3], [0x3fc8_e2c0, 0x3f4a_7cd7, 0x3e83_0126]],
        rotations: [[0xbe09_0671, 0x3f20_8767, 0x3e3e_e56b, 0x3f3e_90e3]; GEOMS],
        box_centers: [[0.0; 3]; GEOMS],
    },
    Witness {
        name: "plane second with explicit margin",
        radii: [0.0, 1.7],
        order: [1, 0],
        explicit: true,
        positions: [[0; 3], [0xbfbc_f341, 0xbf3a_ccf6, 0xbf1f_102f]],
        rotations: [[0xbea9_1409, 0xbf4f_dbd4, 0x3e06_8559, 0x3eed_1702]; GEOMS],
        box_centers: [[0.0; 3]; GEOMS],
    },
    Witness {
        name: "oriented boxes",
        radii: [2.0, 1.7],
        order: [0, 1],
        explicit: false,
        positions: [[0; 3], [0x3ee6_9730, 0xbe9c_759a, 0x3e5f_0296]],
        rotations: [[0x3e4c_ad6b, 0xbf6a_94ed, 0x3e78_0017, 0xbe7e_6773]; GEOMS],
        box_centers: [[0.0; 3]; GEOMS],
    },
    Witness {
        name: "oriented boxes with explicit margin",
        radii: [2.0, 1.7],
        order: [0, 1],
        explicit: true,
        positions: [[0; 3], [0x3ed5_4c13, 0xbe84_4ad7, 0xbe95_6892]],
        rotations: [[0x3f1c_7541, 0x3f35_14d5, 0xbcb0_d6e1, 0xbeb5_80e7]; GEOMS],
        box_centers: [[0.0; 3]; GEOMS],
    },
    Witness {
        name: "independently rotated boxes with local centers",
        radii: [2.0, 1.7],
        order: [0, 1],
        explicit: false,
        positions: [
            [0x3dad_73a0, 0xbef3_f460, 0x3ba3_0020],
            [0x3f10_1872, 0x3eba_29ea, 0x3f14_37df],
        ],
        rotations: [
            [0xbecc_b256, 0x3f39_99a9, 0x3ed8_0919, 0x3ebd_2964],
            [0x3dc2_4b71, 0x3f72_2ea5, 0xbe8e_471e, 0xbe0c_7787],
        ],
        box_centers: [[0.115, -0.23, 0.41], [-0.18, 0.25, -0.04]],
    },
];

fn upload(driver: &CudaDriver, words: impl IntoIterator<Item = u32>) -> Result<CUdeviceptr> {
    let bytes: Vec<u8> = words.into_iter().flat_map(u32::to_le_bytes).collect();
    let buffer = driver.alloc_bytes(bytes.len())?;
    driver.copy_bytes_h2d(buffer, &bytes)?;
    Ok(buffer)
}

fn outputs(driver: &CudaDriver) -> Result<Buffers> {
    let mut buffers = Buffers::new(WORLDS);
    for (name, words) in [
        ("ncollision", 1),
        ("collision_pair", WORLDS * 2),
        ("collision_pairid", WORLDS * 2),
        ("collision_worldid", WORLDS),
    ] {
        upload_initial_buffer(driver, &mut buffers, name, &vec![0; words * WORD])?;
    }
    Ok(buffers)
}

impl Witness {
    fn arguments(
        &self,
        driver: &CudaDriver,
        buffers: &Buffers,
        padding: usize,
    ) -> Result<Vec<Arg>> {
        let positions = (-STEPS_EITHER_SIDE..=STEPS_EITHER_SIDE).flat_map(|offset| {
            let [left, [x, y, z]] = self.positions;
            [left, [x.wrapping_add_signed(offset), y, z]]
                .into_iter()
                .flatten()
        });
        let orientations = std::iter::repeat_n(0, padding).chain(
            std::iter::repeat_n(self.rotations, WORLDS)
                .flatten()
                .flatten(),
        );
        let orientation_base = upload(driver, orientations)? + (padding * WORD) as u64;
        let [left_center, right_center] = self.box_centers;
        let bounds = [
            left_center,
            [0.3, 0.45, 0.6],
            right_center,
            [0.21, 0.42, 0.35],
        ];
        let float = |words: &[f32]| upload(driver, words.iter().map(|value| value.to_bits()));
        let unused = || warp_abi::contiguous(0, WORD, &[]);
        let tensor = warp_abi::contiguous;
        let types = if self.radii[0] == 0.0 { [0, 5] } else { [5, 5] };
        let pair = if self.explicit {
            [0, u32::MAX]
        } else {
            [u32::MAX; 2]
        };
        Ok(vec![
            warp_abi::domain(&[WORLDS, 1], 1),
            tensor(upload(driver, types)?, WORD, &[GEOMS]),
            unused(),
            unused(),
            tensor(float(bounds.as_flattened())?, 3 * WORD, &[1, GEOMS, 2]),
            tensor(float(&self.radii)?, WORD, &[1, GEOMS]),
            tensor(float(&[0.021, 0.049])?, WORD, &[1, GEOMS]),
            tensor(float(&[0.001, 0.005])?, WORD, &[1, GEOMS]),
            tensor(float(&[0.051])?, WORD, &[1, 1]),
            tensor(float(&[0.009])?, WORD, &[1, 1]),
            tensor(upload(driver, self.order)?, 2 * WORD, &[1]),
            tensor(upload(driver, pair)?, 2 * WORD, &[1]),
            tensor(upload(driver, positions)?, 3 * WORD, &[WORLDS, GEOMS]),
            tensor(orientation_base, 4 * WORD, &[WORLDS, GEOMS]),
            unused(),
            Arg::Unsigned(WORLDS as u32),
            unused(),
            unused(),
            tensor(buffers["ncollision"], WORD, &[1]),
            tensor(buffers["collision_pair"], 2 * WORD, &[WORLDS]),
            tensor(buffers["collision_pairid"], 2 * WORD, &[WORLDS]),
            tensor(buffers["collision_worldid"], WORD, &[WORLDS]),
        ])
    }
}

fn run(
    driver: &CudaDriver,
    function: CUfunction,
    arguments: &[Arg],
    buffers: &Buffers,
) -> Result<Vec<Record>> {
    let stage = CudaGraphStage::Kernel(CudaKernelStage {
        function,
        grid: [1, 1, 1],
        block: [BLOCK, 1, 1],
        shared_bytes: 0,
        arguments,
        predecessors: &[],
    });
    driver.copy_bytes_h2d(buffers["ncollision"], &[0; WORD])?;
    let graph = unsafe { driver.build_graph(&[stage])? };
    unsafe { graph.enqueue(CUstream::null())? };
    driver.synchronize()?;
    let mut count = [0; WORD];
    driver.copy_bytes_d2h(&mut count, buffers["ncollision"])?;
    let count = u32::from_le_bytes(count) as usize;
    if count > WORLDS {
        return Err("broadphase cutoff replay overflowed its queue".into());
    }
    download_queue(driver, buffers, count)
}

pub(super) fn compare(driver: &CudaDriver, cubins: &Path, warp: &Path) -> Result<()> {
    let stock = driver.get_function(driver.load_cubin(warp)?, WARP_ENTRY)?;
    let native = driver.get_function(
        driver.load_cubin(&cubins.join("broadphase.cubin"))?,
        "SonicResidentBroadphase",
    )?;
    let buffers = outputs(driver)?;
    for witness in WITNESSES {
        for padding in [0, 1] {
            let arguments = witness.arguments(driver, &buffers, padding)?;
            let reference = run(driver, stock, &arguments, &buffers)?;
            if reference.is_empty() || reference.len() == WORLDS {
                return Err(format!(
                    "cutoff witness {} no longer straddles the boundary",
                    witness.name
                )
                .into());
            }
            let candidate = run(driver, native, &arguments, &buffers)?;
            if reference != candidate {
                return Err(format!(
                    "broadphase cutoff {}, quaternion padding {padding}: expected {reference:?}, got {candidate:?}",
                    witness.name,
                ).into());
            }
        }
    }
    println!(
        "SONIC 089 broadphase cutoff decisions: {} matched",
        WITNESSES.len() * 2 * WORLDS
    );
    Ok(())
}
