//! Launch the compiler-issued pointwise Map with the target's occupancy budget.

use std::ffi::c_void;

use super::{CUdeviceptr, CUfunction, CUmodule, CUstream, CudaDriver, cuda_check};
use crate::MlirError;

/// Launch fields from a compiled CUDA Map's dispatch manifest.
pub struct CudaMapEntry<'symbol> {
    pub symbol: &'symbol str,
    pub workers_per_world: u32,
    pub block_threads: u32,
    pub occupancy_waves: u32,
    pub workspace_bytes_per_thread: usize,
}

/// Device pointers in the Map's ABI order. Use zero for an omitted status buffer.
pub struct CudaMapBuffers {
    pub inputs: CUdeviceptr,
    pub results: CUdeviceptr,
    pub workspace: CUdeviceptr,
    pub status: CUdeviceptr,
}

/// A CUDA kernel and its physical launch dimensions for a fixed world count.
pub struct CudaMap<'device> {
    driver: &'device CudaDriver,
    function: CUfunction,
    worlds: u32,
    blocks: u32,
    block_threads: u32,
    workspace_bytes: usize,
}

impl CudaDriver {
    /// Bind the entry and size the launch using its compiled GPU occupancy.
    ///
    /// # Safety
    ///
    /// The module must belong to this context. The entry must describe the exact
    /// generated symbol and the module must outlive all work using the binding.
    #[cfg_attr(coverage_nightly, coverage(off))]
    pub unsafe fn bind_pointwise_map(
        &self,
        module: CUmodule,
        entry: CudaMapEntry<'_>,
        worlds: u32,
    ) -> Result<CudaMap<'_>, MlirError> {
        self.in_context(|| {
            let function = self.get_function(module, entry.symbol)?;
            let resident = if worlds == 0 || entry.occupancy_waves == 0 {
                None
            } else {
                Some(self.resident_map_blocks(function, entry.block_threads)?)
            };
            let (blocks, workspace_bytes) =
                map_grid(&entry, worlds, resident).ok_or_else(|| MlirError::InvalidInput {
                    operation: "bind_pointwise_map",
                    message: "Map dimensions exceed the CUDA launch or workspace domain".into(),
                })?;
            Ok(CudaMap {
                driver: self,
                function,
                worlds,
                blocks,
                block_threads: entry.block_threads,
                workspace_bytes,
            })
        })
    }

    fn resident_map_blocks(&self, function: CUfunction, threads: u32) -> Result<u64, MlirError> {
        const MULTIPROCESSOR_COUNT: i32 = 16;
        let mut processors = 0;
        let mut blocks = 0;
        cuda_check(
            unsafe { (self.device_attribute)(&mut processors, MULTIPROCESSOR_COUNT, self.device) },
            "cuDeviceGetAttribute(MULTIPROCESSOR_COUNT)",
        )?;
        cuda_check(
            unsafe { (self.occupancy)(&mut blocks, function.0, threads as i32, 0) },
            "cuOccupancyMaxActiveBlocksPerMultiprocessor",
        )?;
        Ok(processors.max(0) as u64 * blocks.max(0) as u64)
    }
}

impl CudaMap<'_> {
    pub fn workspace_bytes(&self) -> usize {
        self.workspace_bytes
    }

    /// Run the Map on resident device buffers.
    ///
    /// # Safety
    ///
    /// The stream and every buffer, including pointers inside `inputs`, must
    /// belong to this context. Buffers must satisfy the types, alignment and
    /// extents in the compiler's manifest, remain alive through completion,
    /// and be synchronized with other users. Outputs and workspace must be
    /// disjoint and may not overlap inputs.
    #[cfg_attr(coverage_nightly, coverage(off))]
    pub unsafe fn enqueue(
        &self,
        buffers: &CudaMapBuffers,
        stream: CUstream,
    ) -> Result<(), MlirError> {
        if self.blocks == 0 {
            return Ok(());
        }
        let mut arguments = [
            (&raw const buffers.inputs).cast::<c_void>().cast_mut(),
            (&raw const buffers.results).cast::<c_void>().cast_mut(),
            (&raw const buffers.workspace).cast::<c_void>().cast_mut(),
            (&raw const buffers.status).cast::<c_void>().cast_mut(),
            (&raw const self.worlds).cast::<c_void>().cast_mut(),
        ];
        self.driver.in_context(|| {
            cuda_check(
                unsafe {
                    (self.driver.cu_launch_kernel)(
                        self.function.0,
                        self.blocks,
                        1,
                        1,
                        self.block_threads,
                        1,
                        1,
                        0,
                        stream.0,
                        arguments.as_mut_ptr(),
                        std::ptr::null_mut(),
                    )
                },
                "cuLaunchKernel(pointwise_map)",
            )
        })
    }
}

fn map_grid(entry: &CudaMapEntry<'_>, worlds: u32, resident: Option<u64>) -> Option<(u32, usize)> {
    let block = u64::from(entry.block_threads);
    let workers = u64::from(worlds) * u64::from(entry.workers_per_world);
    if entry.workers_per_world == 0 || !(32..=1024).contains(&block) || !block.is_multiple_of(32) {
        return None;
    }
    let full = workers.div_ceil(block);
    let cap = resident.map_or(u64::MAX, |count| {
        count.saturating_mul(u64::from(entry.occupancy_waves))
    });
    let grid = full.min(cap).min(i32::MAX as u64);
    if grid == 0 && workers != 0 {
        return None;
    }
    let workspace = usize::try_from(workers.min(grid * block))
        .ok()?
        .checked_mul(entry.workspace_bytes_per_thread)?;
    Some((grid as u32, workspace))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn map_grid_caps_physical_threads_and_sizes_workspace() {
        let entry = CudaMapEntry {
            symbol: "map",
            workers_per_world: 1000,
            block_threads: 128,
            occupancy_waves: 8,
            workspace_bytes_per_thread: 16,
        };
        assert_eq!(map_grid(&entry, 0, None), Some((0, 0)));
        assert_eq!(map_grid(&entry, 1, Some(2)), Some((8, 16_000)));
        assert_eq!(map_grid(&entry, 10, Some(2)), Some((16, 32_768)));
        assert_eq!(map_grid(&entry, 10, None), Some((79, 160_000)));
        assert_eq!(map_grid(&entry, 10, Some(0)), None);
    }
}
