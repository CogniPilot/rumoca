//! Launch policy for an already-proven map stage.

use rumoca_pass_schedule::search::{Task, Variant, search};
use serde::Deserialize;
use std::collections::BTreeSet;

use crate::CodegenError;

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
    /// Costs for the same model, target, device and deployment batch.
    pub timings: Vec<CudaMapTiming>,
}

#[derive(Clone, Copy, Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct CudaMapTiming {
    pub family: u32,
    pub points: u32,
    pub block_threads: u32,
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
            timings: Vec::new(),
        }
    }
}

impl CudaMapLaunch {
    pub fn validate(&self) -> Result<(), CodegenError> {
        if self.points_per_thread == 0 {
            return Err(CodegenError::template(
                "CUDA Map points_per_thread must be positive",
            ));
        }
        check_width(self.block_threads)?;
        if self.warp_scratch_bytes > 48 * 1024 - 64 {
            return Err(CodegenError::template(
                "CUDA Map warp_scratch_bytes must fit the 48 KiB static shared-memory budget",
            ));
        }
        let mut seen = BTreeSet::new();
        for t in &self.timings {
            check_width(t.block_threads)?;
            if t.points == 0
                || t.duration_ns == 0
                || !seen.insert((t.family, t.points, t.block_threads))
            {
                return Err(CodegenError::template(
                    "CUDA Map timings require positive points and duration_ns and unique family/points/block_threads",
                ));
            }
        }
        if self
            .timings
            .iter()
            .any(|t| !seen.contains(&(t.family, t.points, self.block_threads)))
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
        timed.sort_by_key(|t| (t.block_threads != self.block_threads, t.block_threads));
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
