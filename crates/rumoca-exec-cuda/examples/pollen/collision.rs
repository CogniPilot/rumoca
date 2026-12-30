// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! The pinned Pollen profile has four implicit mesh pairs in addition to the
//! two plane pairs. The support graph and the frame program share vertex IDs.

mod hulls;

use crate::{
    Arg, BODIES, Buffers, CUdeviceptr, CUfunction, CudaDriver, CudaGraphStage, GEOMS, Path, Result,
    Trace, kernel, real, resident_limits, upload32, upload64,
};
use Arg::{Address, Unsigned};
use rumoca_exec_cuda::CudaFrameUse;

const PAIRS: usize = 4;
const THREADS: u32 = 32;

struct Endpoints {
    ids: [i32; 2 * PAIRS],
    bounds: Vec<f32>,
    bodies: Vec<i64>,
    priority: Vec<i64>,
    reference: Vec<f32>,
    impedance: Vec<f32>,
}

fn candidates(input: &[i32]) -> Result<[i32; 2 * PAIRS]> {
    let (pairs, tail) = input.as_chunks::<2>();
    if pairs.len() != PAIRS + 2 || !tail.is_empty() {
        return Err("expected two plane and four self pairs".into());
    }
    let mut ids = Vec::new();
    for &[a, b] in pairs {
        if !(0 <= a && a < b && b < GEOMS as i32) {
            return Err("bad implicit collision pair".into());
        }
        if a != 0 {
            if ids.as_chunks::<2>().0.contains(&[a, b]) {
                return Err("duplicate mesh pair".into());
            }
            ids.extend([a, b]);
        }
    }
    ids.try_into()
        .map_err(|_| "expected four mesh pairs".into())
}

impl Endpoints {
    fn load(trace: &Trace) -> Result<Self> {
        // soles() also checks mesh types, zero gaps/margins and no explicit pairs.
        trace.soles()?;
        let ids = candidates(&trace.ints("nxn_geom_pair_filtered", 12)?)?;
        let bodies = trace.ints("geom_bodyid", GEOMS)?;
        let radius = trace.reals("geom_rbound", GEOMS)?;
        let boxes = trace.reals("geom_aabb", GEOMS * 6)?;
        let priority = trace.ints("geom_priority", GEOMS)?;
        let dimension = trace.ints("geom_condim", GEOMS)?;
        let mix = trace.reals("geom_solmix", GEOMS)?;
        let reference = trace.reals("geom_solref", GEOMS * 2)?;
        let impedance = trace.reals("geom_solimp", GEOMS * 5)?;
        let mut result = Self {
            ids,
            bounds: Vec::new(),
            bodies: Vec::new(),
            priority: Vec::new(),
            reference: Vec::new(),
            impedance: Vec::new(),
        };
        for id in ids {
            let index = usize::try_from(id)?;
            if !(2..BODIES as i32).contains(&bodies[index])
                || dimension[index] != 3
                || mix[index] != 1.0
                || radius[index] <= 0.
            {
                return Err(format!("unsupported Pollen mesh parameters on geometry {id}").into());
            }
            result.bodies.push(bodies[index].into());
            result.bounds.push(radius[index]);
            result
                .bounds
                .extend_from_slice(&boxes[6 * index..6 * index + 6]);
            result.priority.push(priority[index].into());
            result
                .reference
                .extend_from_slice(&reference[2 * index..2 * index + 2]);
            result
                .impedance
                .extend_from_slice(&impedance[5 * index..5 * index + 5]);
        }
        Ok(result)
    }
}

pub(crate) struct SelfContact {
    pairs: CUfunction,
    rows: CUfunction,
    pair_args: Vec<Arg>,
    row_args: Vec<Arg>,
    pair_workers: usize,
    row_workers: usize,
    /// One float per world for Pollen's unweighted self-contact count sensor.
    pub(crate) found: CUdeviceptr,
    /// Diagnostic [world, implicit pair, witness, 14] with negative unused tags.
    pub(crate) contacts: CUdeviceptr,
}

impl SelfContact {
    pub(crate) fn new(
        driver: &CudaDriver,
        trace: &Trace,
        build: &Path,
        batch: &Buffers,
    ) -> Result<Self> {
        let n = batch.samples;
        let worlds = u32::try_from(batch.worlds)?;
        let capacity = u32::try_from(batch.row_capacity)?;
        if !(1..=u32::MAX / THREADS).contains(&worlds)
            || capacity < 15
            || n > u32::MAX as usize / (batch.row_capacity * 28)
        {
            return Err("Pollen self-contact address range".into());
        }
        let tolerance = trace.reals("ccd_tolerance", 1)?;
        if trace.ints("ccd_iterations", 1)? != [50] || tolerance[0] <= 0. {
            return Err("Pollen mesh CCD requires 50 iterations and positive tolerance".into());
        }
        let source = Endpoints::load(trace)?;
        let hull = hulls::Hulls::load(trace, &source.ids)?;
        let module = driver.load_cubin(&build.join("self/walking-self.cubin"))?;
        let pool = driver.bind_frames(
            module,
            "PollenSelfFrameBytes",
            worlds * THREADS,
            resident_limits::frame_budget()?,
            CudaFrameUse::GridStride { threads: THREADS },
        )?;
        let (blocks, width) = pool.grid().ok_or("missing self-contact worker grid")?;
        if width != THREADS || blocks == 0 {
            return Err("invalid self-contact CUDA frame pool".into());
        }
        let row_workers = (blocks * width) as usize;
        let pair_workers = row_workers.min(PAIRS * batch.worlds);
        let contacts = driver.alloc::<f32>(56 * PAIRS * n)?;
        let material = driver.alloc::<f32>(14 * PAIRS * n)?;
        let found = driver.alloc::<f32>(n)?;
        let pair_args = vec![
            Address(upload32(driver, &source.ids)?),
            Address(real(driver, &source.bounds)?),
            Address(real(driver, &hull.vertices)?),
            Address(upload64(driver, &hull.graph)?),
            Address(real(driver, &hull.normals)?),
            Address(upload64(driver, &hull.incidence)?),
            Address(upload64(driver, &hull.polygons)?),
            Address(real(driver, &tolerance)?),
            Address(batch.geom_pos),
            Address(batch.geom_quat),
            Address(batch.geom_friction),
            Address(upload64(driver, &source.priority)?),
            Address(real(driver, &source.reference)?),
            Address(real(driver, &source.impedance)?),
            Address(contacts),
            Address(material),
            Address(batch.status),
            Address(batch.cursor),
            Unsigned(worlds),
            Address(pool.address()),
        ];
        let row_args = vec![
            Address(upload64(driver, &source.bodies)?),
            Address(batch.spatial),
            Address(batch.velocity),
            Address(batch.contacts),
            Address(contacts),
            Address(material),
            Address(batch.body_invweight0),
            Address(batch.impratio_invsqrt),
            Address(batch.timestep),
            Address(batch.rows),
            Address(found),
            Address(batch.status),
            Address(batch.cursor),
            Unsigned(worlds),
            Unsigned(capacity),
            Address(pool.address()),
        ];
        Ok(Self {
            pairs: driver.get_function(module, "MicroDuckSelfPairs")?,
            rows: driver.get_function(module, "MicroDuckSelfRows")?,
            pair_args,
            row_args,
            pair_workers,
            row_workers,
            found,
            contacts,
        })
    }

    /// A separate graph section after the ordinary terrain rows and before the
    /// Newton solve. The two launches share the exact same private frame pool.
    pub(crate) fn stages(&self) -> [CudaGraphStage<'_>; 2] {
        [
            kernel(self.pairs, self.pair_workers, THREADS, &self.pair_args, &[]),
            kernel(self.rows, self.row_workers, THREADS, &self.row_args, &[0]),
        ]
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn group_implicit_pairs_without_reordering() -> Result<()> {
        let pairs = [0, 10, 1, 8, 2, 9, 0, 12, 4, 8, 10, 12];
        assert_eq!(candidates(&pairs)?, [1, 8, 2, 9, 4, 8, 10, 12]);
        assert!(candidates(&pairs[..10]).is_err());
        let mut duplicate = pairs;
        duplicate[4..6].copy_from_slice(&[1, 8]);
        assert!(candidates(&duplicate).is_err());
        let mut invalid = pairs;
        invalid[11] = GEOMS as i32;
        assert!(candidates(&invalid).is_err());
        Ok(())
    }
}
