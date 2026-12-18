//! Resident CUDA launch for the compiler-issued packed gather ABI.

use super::{CUdeviceptr, CUfunction, CUmodule, CUstream, CudaDriver, cuda_check};
use crate::MlirError;
use std::ffi::c_void;

/// The symbol and launch geometry issued in the packed gather manifest.
pub struct PackedGatherEntry<'symbol> {
    pub symbol: &'symbol str,
    pub vector_cells: u32,
    pub threads_per_block: u32,
}

/// Resident pointers in the packed gather entry's typed ABI order.
pub struct PackedGatherBatch {
    pub matrix: CUdeviceptr,
    pub vector: CUdeviceptr,
    pub skip: CUdeviceptr,
    pub output: CUdeviceptr,
    pub worlds: u32,
}

/// One bound launch with the flat work extent calculated once.
pub struct CudaPackedGather<'device> {
    driver: &'device CudaDriver,
    function: CUfunction,
    grid: u32,
    block: u32,
    batch: PackedGatherBatch,
}

impl CudaDriver {
    /// Resolve and bind a compiler-issued packed gather entry.
    ///
    /// # Safety
    ///
    /// The module and buffers must belong to this context. The entry must be
    /// the matching packed gather symbol from its manifest. The buffers must
    /// cover the issued per-world input and output extents for every world,
    /// with one byte per world for the skip mask. The output must be disjoint
    /// from the inputs. Keep the module and allocations alive until all
    /// enqueued work has completed.
    ///
    /// Coverage exemption: the resident MicroDuck CUDA replay binds this
    /// entry on a GPU host with the CUDA driver and the compiled module.
    #[cfg_attr(coverage_nightly, coverage(off))]
    pub unsafe fn bind_packed_gather(
        &self,
        module: CUmodule,
        entry: PackedGatherEntry<'_>,
        batch: PackedGatherBatch,
    ) -> Result<CudaPackedGather<'_>, MlirError> {
        let grid = gather_grid(batch.worlds, entry.vector_cells, entry.threads_per_block)
            .ok_or_else(|| MlirError::InvalidInput {
                operation: "bind_packed_gather",
                message: "packed gather dimensions exceed the CUDA launch domain".into(),
            })?;
        let function = self.in_context(|| self.get_function(module, entry.symbol))?;
        Ok(CudaPackedGather {
            driver: self,
            function,
            grid,
            block: entry.threads_per_block,
            batch,
        })
    }
}

impl CudaPackedGather<'_> {
    /// Enqueue the checked gather. Skipped worlds keep their previous output.
    ///
    /// # Safety
    ///
    /// The stream must belong to the bound context (or be the default stream).
    /// The allocations must satisfy the binding contract and be synchronized
    /// with any conflicting accesses.
    ///
    /// Coverage exemption: the resident MicroDuck CUDA replay enqueues this
    /// entry on a GPU host and verifies the output after synchronization.
    #[cfg_attr(coverage_nightly, coverage(off))]
    pub unsafe fn enqueue(&self, stream: CUstream) -> Result<(), MlirError> {
        if self.grid == 0 {
            return Ok(());
        }
        let batch = &self.batch;
        let mut arguments = [
            (&raw const batch.matrix).cast::<c_void>().cast_mut(),
            (&raw const batch.vector).cast::<c_void>().cast_mut(),
            (&raw const batch.skip).cast::<c_void>().cast_mut(),
            (&raw const batch.output).cast::<c_void>().cast_mut(),
            (&raw const batch.worlds).cast::<c_void>().cast_mut(),
        ];
        self.driver.in_context(|| {
            cuda_check(
                unsafe {
                    (self.driver.cu_launch_kernel)(
                        self.function.0,
                        self.grid,
                        1,
                        1,
                        self.block,
                        1,
                        1,
                        0,
                        stream.0,
                        arguments.as_mut_ptr(),
                        std::ptr::null_mut(),
                    )
                },
                "cuLaunchKernel(packed_gather)",
            )
        })
    }
}

fn gather_grid(worlds: u32, vector_cells: u32, block: u32) -> Option<u32> {
    if vector_cells == 0 || block == 0 || block > 1024 {
        return None;
    }
    let points = worlds.checked_mul(vector_cells)?;
    let grid = points.div_ceil(block);
    ((u64::from(grid) * u64::from(block)) <= (1_u64 << u32::BITS) && grid <= i32::MAX as u32)
        .then_some(grid)
}

#[cfg(test)]
mod tests {
    use super::gather_grid;

    #[test]
    fn packed_gather_grid_uses_flat_points_and_bounds_padded_threads() {
        assert_eq!(gather_grid(1024, 21, 256), Some(84));
        assert_eq!(gather_grid(0, 21, 256), Some(0));
        assert_eq!(gather_grid(u32::MAX, 4, 256), None);
        assert_eq!(gather_grid(u32::MAX, 1, 1000), None);
        assert_eq!(gather_grid(u32::MAX, 1, 256), Some(16_777_216));
    }
}
