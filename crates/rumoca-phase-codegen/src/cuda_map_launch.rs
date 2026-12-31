//! Launch policy for an already-proven map stage.

mod pair;
mod panels;
mod pullback;
mod scene;
pub(crate) use pair::triangle_tiles;
pub(crate) use panels::mass_panels;
pub(crate) use scene::scene_table;

pub use pair::{BucketOrder, CudaPairLaunch, MassProduct, RecordSchedule};
pub use pullback::{CudaPullback, CudaPullbackTiming};
use rumoca_phase_schedule::search::{Task, Variant, search};
use serde::Deserialize;
use std::{collections::BTreeSet, num::NonZeroU32};

use crate::CodegenError;

// Scalar starts in the typed template view are canonical real literals.
fn unsigned_start(value: &str, maximum: u32) -> Option<u32> {
    value
        .parse::<f64>()
        .ok()
        .filter(|v| (0.0..=f64::from(maximum)).contains(v) && v.fract() == 0.0)
        .map(|v| v as u32)
}

/// Target manifest settings for device-resident CUDA Map stages.
#[derive(Clone, Debug, Deserialize)]
#[serde(default, deny_unknown_fields)]
pub struct CudaMapLaunch {
    pub min_points: u32,
    pub points_per_thread: u32,
    pub block_threads: u32,
    pub occupancy_waves: u32,
    /// Shared scratch available to cooperate on a Map in the ordinary call.
    /// Zero leaves the model entry unchanged.
    pub warp_scratch_bytes: u32,
    /// Private bytes per worker, including bounded linked calls. An omitted
    /// value uses the target's usual local storage budget.
    pub warp_local_bytes: Option<u32>,
    /// Permit fixed-size copies up to this many bytes to expand at the
    /// call site. Zero preserves the usual counted walk for wide arrays.
    pub inline_copy_bytes: u32,
    /// Independent transfers per loop iteration in the counted copy path.
    pub copy_unroll: u32,
    /// Specialize small square temporaries, their indexed vectors, and
    /// one-based folds at this exact extent. Zero preserves dynamic access.
    pub scalarize_extent: u32,
    /// Select the normal-input reciprocal square root only after a proven
    /// positive normal clamp in the same scalar Binary32 program.
    pub clamped_rsqrt: bool,
    /// Costs for the same model, target, device and deployment batch.
    pub timings: Vec<CudaMapTiming>,
    /// Two independent batch regions ordered by an intermediate count.
    pub pair: Option<CudaPairLaunch>,
    pub pullback: CudaPullback,
}

#[derive(Clone, Copy, Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct CudaMapTiming {
    pub family: u32,
    pub points: u32,
    pub block_threads: u32,
    /// Stride of the independent points in a world. An explicit team fits
    /// wholly within one block, which may also host other complete teams.
    pub workers_per_world: Option<u32>,
    /// Bound the grid by this many resident waves. Zero requests the full grid.
    pub occupancy_waves: Option<u32>,
    /// Compiler launch-bound hint. Requires a build for this candidate.
    pub min_blocks_per_sm: Option<NonZeroU32>,
    /// Unroll the strided point loop. One suppresses unrolling.
    pub unroll: Option<NonZeroU32>,
    pub duration_ns: u64,
}

impl Default for CudaMapLaunch {
    fn default() -> Self {
        Self {
            min_points: 1,
            points_per_thread: 1,
            block_threads: 128,
            occupancy_waves: 8,
            warp_scratch_bytes: 0,
            warp_local_bytes: None,
            inline_copy_bytes: 0,
            copy_unroll: 1,
            scalarize_extent: 0,
            clamped_rsqrt: false,
            timings: Vec::new(),
            pair: None,
            pullback: CudaPullback::default(),
        }
    }
}

impl CudaMapLaunch {
    pub(crate) fn workers(&self, points: u32, cost: Option<CudaMapTiming>) -> u32 {
        cost.and_then(|t| t.workers_per_world)
            .unwrap_or_else(|| points.div_ceil(self.points_per_thread))
    }

    pub fn validate(&self) -> Result<(), CodegenError> {
        if self.points_per_thread == 0 {
            return Err(CodegenError::template(
                "CUDA Map points_per_thread must be positive",
            ));
        }
        check_width(self.block_threads)?;
        if !(1..=32).contains(&self.copy_unroll) {
            return Err(CodegenError::template("CUDA copy_unroll must be in 1..=32"));
        }
        if self.scalarize_extent == 1 || self.scalarize_extent > 8 {
            return Err(CodegenError::template(
                "CUDA scalarize_extent must be zero or in 2..=8",
            ));
        }
        self.pullback.validate(self.pair)?;
        if let Some(pair) = self.pair {
            pair.validate()?;
            if pair.workers_per_world.contains(&32)
                && (self.warp_scratch_bytes == 0 || self.min_points == 0)
            {
                return Err(CodegenError::template(
                    "cooperative CUDA pair requires enabled Maps with nonzero warp scratch",
                ));
            }
        }
        if self.warp_scratch_bytes > 48 * 1024 - 64 {
            return Err(CodegenError::template(
                "CUDA Map warp_scratch_bytes must fit the 48 KiB static shared-memory budget",
            ));
        }
        let mut seen = BTreeSet::new();
        let mut baselines = BTreeSet::new();
        for t in &self.timings {
            check_width(t.block_threads)?;
            if t.workers_per_world
                .is_some_and(|n| n == 0 || !t.block_threads.is_multiple_of(n))
            {
                return Err(CodegenError::template(
                    "CUDA Map workers_per_world must be a positive divisor of block_threads",
                ));
            }
            let workers = self.workers(t.points, Some(*t));
            let waves = t.occupancy_waves.unwrap_or(self.occupancy_waves);
            let shape = (
                t.block_threads,
                workers,
                waves,
                t.min_blocks_per_sm,
                t.unroll,
            );
            if t.points == 0 || t.duration_ns == 0 || !seen.insert((t.family, t.points, shape)) {
                return Err(CodegenError::template(
                    "CUDA Map timings require positive points and duration_ns and unique launch configurations per family and point count",
                ));
            }
            if t.block_threads == self.block_threads {
                baselines.insert((t.family, t.points));
            }
        }
        if self
            .timings
            .iter()
            .any(|t| !baselines.contains(&(t.family, t.points)))
        {
            return Err(CodegenError::template(
                "CUDA Map timings must include the baseline block_threads",
            ));
        }
        Ok(())
    }

    pub(crate) fn select(
        &self,
        family: u32,
        points: u32,
    ) -> Result<Option<CudaMapTiming>, CodegenError> {
        let mut timed: Vec<_> = self
            .timings
            .iter()
            .copied()
            .filter(|t| t.family == family && t.points == points)
            .collect();
        if timed.is_empty() {
            return Ok(None);
        }
        // A map entry has one width for every invocation. With one ordered
        // stream and no cross-stage tradeoff, each minimum is independent.
        let default = self.workers(points, None);
        timed.sort_by_key(|t| {
            let workers = self.workers(points, Some(*t));
            let waves = t.occupancy_waves.unwrap_or(self.occupancy_waves);
            (
                t.block_threads != self.block_threads,
                workers != default,
                waves != self.occupancy_waves,
                t.min_blocks_per_sm,
                t.unroll,
                t.block_threads,
                workers,
                waves,
            )
        });
        let task = Task {
            predecessors: vec![],
            variants: timed
                .iter()
                .map(|t| Variant {
                    resources: vec![()],
                    duration_ns: t.duration_ns,
                })
                .collect(),
        };
        let plan = search(&[task], 2).map_err(|e| CodegenError::template(e.to_string()))?;
        Ok(Some(timed[plan.choices[0]]))
    }
}

fn check_width(threads: u32) -> Result<(), CodegenError> {
    if !(32..=1024).contains(&threads) || !threads.is_multiple_of(32) {
        return Err(CodegenError::template(
            "CUDA Map block_threads must be a multiple of 32 between 32 and 1024",
        ));
    }
    Ok(())
}
