// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the reference's enabled geometry pairs to shared static terrain
//! poses and the moving suffix produced by the kinematics graph.

use super::bindings::{Arg, Bindings, Launch, Result};
use rumoca_exec_cuda::{CUmodule, CudaDriver, CudaGraphStage};
use std::path::Path;

const THREADS: u32 = 256;
const STATIC: usize = 1777;
const MOVING: usize = 75;
const GEOMS: usize = STATIC + MOVING;
const PAIRS: usize = 3558;
const CAPACITY: usize = 200;

fn check_pairs(types: &[i32], pairs: &[i32]) -> Result<()> {
    // HFIELD, BOX, MESH use MuJoCo's ascending geometry type order.
    if types.len() != GEOMS
        || types[..STATIC].iter().any(|&t| !matches!(t, 1 | 6))
        || types[STATIC..].iter().any(|&t| t != 7)
        || pairs.len() != PAIRS * 2
    {
        return Err("expected Velocity2 terrain and mesh geometry".into());
    }
    let mut last = None;
    let mut moving = 0;
    for row in pairs.as_chunks::<2>().0 {
        let (a, b) = (usize::try_from(row[0])?, usize::try_from(row[1])?);
        if a >= b || !(STATIC..GEOMS).contains(&b) || last.is_some_and(|p| p >= (a, b)) {
            return Err("invalid filtered pair order or geometry index".into());
        }
        moving += usize::from(a >= STATIC);
        last = Some((a, b));
    }
    if moving != 4 {
        return Err("expected four Velocity2 self-contact pairs".into());
    }
    Ok(())
}

pub(crate) struct Broadphase {
    clear: Launch,
    candidates: Launch,
    compare: Option<Launch>,
    publish: Option<Launch>,
}

fn cache_launches(driver: &CudaDriver, module: CUmodule, b: &Bindings) -> Result<(Launch, Launch)> {
    use Arg::{Address, Unsigned};
    let n = b.worlds;
    let words = n
        .checked_mul(MOVING * 12)
        .ok_or("geometry snapshot overflow")?;
    let count = u32::try_from(words)?;
    let state = b.data_i32("geometry_cache", &[4])?;
    let initial: Vec<_> = [1_i32, -1, 0, 0]
        .into_iter()
        .flat_map(i32::to_ne_bytes)
        .collect();
    driver.copy_bytes_h2d(state, &initial)?;
    let compare = Launch::new(
        driver,
        module,
        "BacklashCompareGeometry",
        count.div_ceil(THREADS),
        THREADS,
        vec![
            Address(b.data("geom_xpos", &[n, MOVING, 3])?),
            Address(b.data("geom_xmat", &[n, MOVING, 3, 3])?),
            Unsigned(count),
            Address(driver.alloc::<f32>(words)?),
            Address(state),
        ],
    )?;
    let publish = Launch::new(
        driver,
        module,
        "BacklashPublishGeometry",
        1,
        1,
        vec![
            Address(state),
            Address(b.data_i32("ncollision", &[1])?),
            Address(b.data_i32("nacon", &[1])?),
        ],
    )?;
    Ok((compare, publish))
}

impl Broadphase {
    pub(crate) fn new(
        driver: &CudaDriver,
        cubin: &Path,
        b: &Bindings,
        reuse: bool,
    ) -> Result<Self> {
        use Arg::{Address, Unsigned};
        let n = b.worlds;
        let total = u32::try_from(n.checked_mul(PAIRS).ok_or("pair count overflow")?)?;
        let capacity = n * CAPACITY;
        check_pairs(
            &b.read_model_i32(driver, "geom_type", &[GEOMS])?,
            &b.read_model_i32(driver, "nxn_geom_pair_filtered", &[PAIRS, 2])?,
        )?;
        let module = driver.load_cubin(cubin)?;
        let count = b.data_i32("ncollision", &[1])?;
        let clear = Launch::new(
            driver,
            module,
            "BacklashClear",
            1,
            1,
            vec![Address(count), Address(b.data_i32("nacon", &[1])?)],
        )?;
        let mut args = vec![
            Address(b.model_i32("nxn_geom_pair_filtered", &[PAIRS, 2])?),
            Address(b.model_i32("nxn_pairid_filtered", &[PAIRS, 2])?),
            Address(b.model("geom_bounds", &[GEOMS, 7])?),
            Address(b.model("fixed_xpos", &[STATIC, 3])?),
            Address(b.model("fixed_xmat", &[STATIC, 3, 3])?),
            Address(b.data("geom_xpos", &[n, MOVING, 3])?),
            Address(b.data("geom_xmat", &[n, MOVING, 3, 3])?),
            Address(count),
            Address(b.data_i32("collision_pair", &[capacity, 2])?),
            Address(b.data_i32("collision_pairid", &[capacity, 2])?),
            Address(b.data_i32("collision_worldid", &[capacity])?),
            Address(b.data_i32("status", &[1])?),
            Unsigned(total),
            Unsigned(PAIRS as u32),
            Unsigned(STATIC as u32),
            Unsigned(MOVING as u32),
            Unsigned(u32::try_from(capacity)?),
        ];
        let cached = reuse
            .then(|| cache_launches(driver, module, b))
            .transpose()?;
        let name = if reuse {
            args.push(Address(b.data_i32("geometry_cache", &[4])?));
            "BacklashCandidatesIfChanged"
        } else {
            "BacklashCandidates"
        };
        let candidates = Launch::new(driver, module, name, total.div_ceil(THREADS), THREADS, args)?;
        let (compare, publish) = cached.unzip();
        Ok(Self {
            clear,
            candidates,
            compare,
            publish,
        })
    }

    pub(crate) fn stages(&self) -> Vec<CudaGraphStage<'_>> {
        let mut stages = vec![self.clear.stage(&[])];
        if let Some(compare) = &self.compare {
            stages.push(compare.stage(&[0]));
            stages.push(self.candidates.stage(&[1]));
        } else {
            stages.push(self.candidates.stage(&[0]));
        }
        stages
    }

    pub(crate) fn publish(&self) -> Option<[CudaGraphStage<'_>; 1]> {
        self.publish.as_ref().map(|s| [s.stage(&[])])
    }
}

#[cfg(test)]
mod tests {
    use super::super::bindings::Array;
    use super::*;
    use rumoca_exec_cuda::CUstream;

    fn test_storage(driver: &CudaDriver) -> Result<Bindings> {
        let mut b = Bindings {
            worlds: 1,
            model: Default::default(),
            data: Default::default(),
        };
        for (key, dtype, shape) in [
            ("geometry_cache", "i32", vec![4]),
            ("ncollision", "i32", vec![1]),
            ("nacon", "i32", vec![1]),
            ("geom_xpos", "f32", vec![1, MOVING, 3]),
            ("geom_xmat", "f32", vec![1, MOVING, 3, 3]),
        ] {
            let bytes = 4 * shape.iter().product::<usize>();
            let addr = driver.alloc_bytes(bytes)?;
            driver.copy_bytes_h2d(addr, &vec![0; bytes])?;
            b.data.insert(
                key.to_owned(),
                Array {
                    addr,
                    dtype: dtype.into(),
                    shape,
                },
            );
        }
        Ok(b)
    }

    #[test]
    #[ignore = "requires CUDA and RUMOCA_BROADPHASE_CUBIN"]
    fn cache_invalidation_checks_positions_rotations_and_partial_warps() -> Result<()> {
        let driver = CudaDriver::new()?;
        let module = driver.load_cubin(Path::new(&std::env::var("RUMOCA_BROADPHASE_CUBIN")?))?;
        let b = test_storage(&driver)?;
        let (compare, publish) = cache_launches(&driver, module, &b)?;
        // SAFETY: all allocations and kernel arguments are owned for this graph's lifetime.
        let graph = unsafe { driver.build_graph(&[compare.stage(&[]), publish.stage(&[0])])? };
        let check = |value: i32, expected: i32| -> Result<()> {
            for field in ["ncollision", "nacon"] {
                driver.copy_bytes_h2d(b.data[field].addr, &value.to_ne_bytes())?;
            }
            // SAFETY: all transfers and graph nodes are ordered on the default stream.
            unsafe { graph.enqueue(CUstream::null())? };
            driver.stream_synchronize(CUstream::null())?;
            for field in ["ncollision", "nacon"] {
                let mut actual = [0; 4];
                driver.copy_bytes_d2h(&mut actual, b.data[field].addr)?;
                assert_eq!(i32::from_ne_bytes(actual), expected);
            }
            Ok(())
        };
        check(7, 7)?;
        check(0, 7)?;
        driver.copy_bytes_h2d(b.data["geom_xpos"].addr + 4 * 19, &(-0_f32).to_ne_bytes())?;
        check(9, 9)?;
        check(0, 9)?;
        let last = (MOVING * 9 - 1) as u64;
        driver.copy_bytes_h2d(b.data["geom_xmat"].addr + 4 * last, &1u32.to_ne_bytes())?;
        check(11, 11)?;
        check(0, 11)
    }

    #[test]
    fn candidate_order_requires_unique_pairs_with_a_moving_endpoint() {
        let mut types = vec![6; GEOMS];
        types[0] = 1;
        types[STATIC..].fill(7);
        let mut pairs = Vec::new();
        for a in 0..STATIC as i32 {
            pairs.extend([a, 1803, a, 1849]);
        }
        for b in 1784..1788 {
            pairs.extend([1783, b]);
        }
        assert!(check_pairs(&types, &pairs).is_ok());
        for bad in [[-1, 1803], [0, 1], [0, 1849], [0, 1852], [1803, 1803]] {
            pairs[..2].copy_from_slice(&bad);
            assert!(check_pairs(&types, &pairs).is_err());
        }
    }
}
