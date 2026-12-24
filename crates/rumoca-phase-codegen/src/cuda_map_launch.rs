//! Launch policy for an already-proven map stage.

use serde::Deserialize;

use crate::CodegenError;

/// Target manifest settings for device-resident CUDA Map stages.
#[derive(Clone, Copy, Debug, Deserialize)]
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
        }
    }
}

impl CudaMapLaunch {
    pub fn validate(self) -> Result<(), CodegenError> {
        if self.points_per_thread == 0 {
            return Err(CodegenError::template(
                "CUDA Map points_per_thread must be positive",
            ));
        }
        if !(32..=1024).contains(&self.block_threads) || !self.block_threads.is_multiple_of(32) {
            return Err(CodegenError::template(
                "CUDA Map block_threads must be a multiple of 32 between 32 and 1024",
            ));
        }
        if self.warp_scratch_bytes > 48 * 1024 - 64 {
            return Err(CodegenError::template(
                "CUDA Map warp_scratch_bytes must fit the 48 KiB static shared-memory budget",
            ));
        }
        Ok(())
    }
}
