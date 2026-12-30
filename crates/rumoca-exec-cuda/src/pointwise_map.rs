//! Launch the compiler-issued pointwise Map with the target's occupancy budget.

mod residency;

use std::ptr;

use super::{
    CUdeviceptr, CUfunction, CUmodule, CUstream, CudaDriver, CudaGraph, CudaKernelArgument,
    CudaKernelStage, cuda_check,
};
use crate::CudaError;

/// Device limits used to estimate the residency of alternative builds.
#[derive(Clone, Copy, Debug)]
pub struct CudaSmLimits {
    pub warp_size: u32,
    pub threads: u32,
    pub blocks: u32,
    pub registers: u32,
    pub shared_bytes: u32,
    /// Driver overhead charged separately for each resident block.
    pub reserved_bytes_per_block: u32,
}

/// Resources of a compiled kernel before adding any dynamic shared memory.
#[derive(Clone, Copy, Debug)]
pub struct CudaKernelResources {
    /// Maximum legal block width of the loaded entry, including launch bounds.
    pub max_threads_per_block: u32,
    pub registers_per_thread: u32,
    pub shared_bytes_per_block: u32,
    pub local_bytes_per_thread: u32,
    /// Per-function limit, after accounting for static storage and any opt-in.
    pub max_dynamic_shared_bytes: u32,
}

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

/// A bound Map invocation and its predecessor indices in the prepared order.
pub struct CudaMapGraphStage<'stage, 'device> {
    pub map: &'stage CudaMap<'device>,
    pub buffers: &'stage CudaMapBuffers,
    pub predecessors: &'stage [usize],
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
    /// Compute capability of the CUDA device this context actually uses.
    pub fn compute_capability(&self) -> Result<(u32, u32), CudaError> {
        self.in_context(|| {
            // CU_DEVICE_ATTRIBUTE_COMPUTE_CAPABILITY_{MAJOR,MINOR} in cuda.h.
            Ok((self.device_limit(75)?, self.device_limit(76)?))
        })
    }

    /// Size of the L2 cache available on this device, in bytes.
    pub fn l2_cache_bytes(&self) -> Result<u32, CudaError> {
        self.in_context(|| self.device_limit(38))
    }

    /// PCI domain, bus and device of this context, even with CUDA_VISIBLE_DEVICES.
    pub fn pci_address(&self) -> Result<(u32, u32, u32), CudaError> {
        self.in_context(|| {
            Ok((
                self.device_limit(50)?,
                self.device_limit(33)?,
                self.device_limit(34)?,
            ))
        })
    }

    pub(super) fn device_limit(&self, key: i32) -> Result<u32, CudaError> {
        let mut value = 0;
        cuda_check(
            unsafe { (self.device_attribute)(&mut value, key, self.device) },
            "cuDeviceGetAttribute",
        )?;
        Ok(value.max(0) as u32)
    }

    /// Hardware ceilings for one SM. Use `resident_blocks` for actual occupancy.
    pub fn sm_limits(&self) -> Result<CudaSmLimits, CudaError> {
        self.in_context(|| {
            let attribute = |key| self.device_limit(key);
            // CUdevice_attribute values from cuda.h.
            Ok(CudaSmLimits {
                warp_size: attribute(10)?,
                threads: attribute(39)?,
                blocks: attribute(106)?,
                registers: attribute(82)?,
                shared_bytes: attribute(81)?,
                reserved_bytes_per_block: attribute(111)?,
            })
        })
    }

    /// Query a kernel loaded by this driver while its module is alive.
    /// Local memory includes stack storage as well as register spills.
    pub fn kernel_resources(&self, function: CUfunction) -> Result<CudaKernelResources, CudaError> {
        type Lookup = unsafe extern "C" fn(*mut i32, i32, super::CUfunctionRaw) -> super::CUresult;
        let lookup: libloading::Symbol<'_, Lookup> = unsafe {
            self._lib.get(b"cuFuncGetAttribute\0")
        }
        .map_err(|error| CudaError::MissingSymbol(format!("cuFuncGetAttribute: {error}")))?;
        self.in_context(|| {
            let attribute = |key| -> Result<u32, CudaError> {
                let mut value = 0;
                cuda_check(
                    unsafe { lookup(&mut value, key, function.0) },
                    "cuFuncGetAttribute",
                )?;
                Ok(value.max(0) as u32)
            };
            // CUfunction_attribute values from cuda.h.
            Ok(CudaKernelResources {
                max_threads_per_block: attribute(0)?,
                registers_per_thread: attribute(4)?,
                shared_bytes_per_block: attribute(1)?,
                local_bytes_per_thread: attribute(3)?,
                max_dynamic_shared_bytes: attribute(8)?,
            })
        })
    }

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
    ) -> Result<CudaMap<'_>, CudaError> {
        self.in_context(|| {
            let function = self.get_function(module, entry.symbol)?;
            let resident = if worlds == 0 || entry.occupancy_waves == 0 {
                None
            } else {
                Some(self.resident_map_blocks(function, entry.block_threads, 0)?)
            };
            let (blocks, workspace_bytes) =
                map_grid(&entry, worlds, resident).ok_or_else(|| CudaError::InvalidInput {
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

    /// Number of blocks in one resident wave for a compiled kernel with
    /// no dynamic shared memory. Grid-stride kernels can use this at capture.
    pub fn resident_blocks(&self, function: CUfunction, threads: u32) -> Result<u64, CudaError> {
        self.resident_blocks_with_shared(function, threads, 0)
    }

    /// Number of blocks that can run concurrently across the device. Pass the
    /// same dynamic shared memory per block as the kernel launch.
    pub fn resident_blocks_with_shared(
        &self,
        function: CUfunction,
        threads: u32,
        shared_bytes: u32,
    ) -> Result<u64, CudaError> {
        self.in_context(|| self.resident_map_blocks(function, threads, shared_bytes))
    }

    /// Return the driver's suggested (threads per block, minimum grid size)
    /// for maximum occupancy with fixed dynamic shared memory per block.
    pub fn suggested_launch(
        &self,
        function: CUfunction,
        shared_bytes: u32,
    ) -> Result<(u32, u64), CudaError> {
        self.in_context(|| {
            let (mut grid, mut block) = (0, 0);
            cuda_check(
                unsafe {
                    (self.potential_block_size)(
                        &mut grid,
                        &mut block,
                        function.0,
                        None,
                        shared_bytes as usize,
                        0,
                    )
                },
                "cuOccupancyMaxPotentialBlockSize",
            )?;
            if grid <= 0 || block <= 0 {
                return Err(CudaError::InvalidInput {
                    operation: "suggested_launch",
                    message: format!(
                        "invalid CUDA occupancy suggestion {grid} blocks of {block} threads"
                    ),
                });
            }
            Ok((block as u32, grid as u64))
        })
    }

    /// Size a logical grid from the device thread limit alone. Use this
    /// when the assignment of items to threads is part of the algorithm.
    /// Use `resident_blocks` for compiled kernel occupancy.
    pub fn thread_capacity_blocks(&self, threads: u32) -> Result<u32, CudaError> {
        const MAX_THREADS_PER_MULTIPROCESSOR: i32 = 39;
        self.in_context(|| {
            let mut limit = 0;
            cuda_check(
                unsafe {
                    (self.device_attribute)(&mut limit, MAX_THREADS_PER_MULTIPROCESSOR, self.device)
                },
                "cuDeviceGetAttribute(MAX_THREADS_PER_MULTIPROCESSOR)",
            )?;
            thread_grid(self.multiprocessors()?, limit.max(0) as u32, threads).ok_or_else(|| {
                CudaError::InvalidInput {
                    operation: "thread_capacity_blocks",
                    message: "invalid device thread capacity or block size".into(),
                }
            })
        })
    }

    /// Number of streaming multiprocessors on this device.
    pub fn multiprocessor_count(&self) -> Result<u32, CudaError> {
        self.in_context(|| self.multiprocessors())
    }

    fn multiprocessors(&self) -> Result<u32, CudaError> {
        const MULTIPROCESSOR_COUNT: i32 = 16;
        let mut processors = 0;
        cuda_check(
            unsafe { (self.device_attribute)(&mut processors, MULTIPROCESSOR_COUNT, self.device) },
            "cuDeviceGetAttribute(MULTIPROCESSOR_COUNT)",
        )?;
        Ok(processors.max(0) as u32)
    }

    fn resident_map_blocks(
        &self,
        function: CUfunction,
        threads: u32,
        shared_bytes: u32,
    ) -> Result<u64, CudaError> {
        let processors = self.multiprocessors()?;
        let mut blocks = 0;
        cuda_check(
            unsafe {
                (self.occupancy)(
                    &mut blocks,
                    function.0,
                    threads as i32,
                    shared_bytes as usize,
                )
            },
            "cuOccupancyMaxActiveBlocksPerMultiprocessor",
        )?;
        Ok(u64::from(processors) * blocks.max(0) as u64)
    }

    /// Build a resident graph from the checked Map composition.
    ///
    /// # Safety
    ///
    /// Every stage must satisfy the Map buffer contract. Modules and all device
    /// buffers must stay alive through graph execution. Input table changes and
    /// buffer reuse must be ordered with all graph launches. Dependencies must
    /// cover each producer whose output the stage reads.
    pub unsafe fn build_pointwise_graph(
        &self,
        stages: &[CudaMapGraphStage<'_, '_>],
    ) -> Result<CudaGraph<'_>, CudaError> {
        let args = stages
            .iter()
            .map(|stage| {
                if !ptr::eq(self, stage.map.driver) {
                    return Err(CudaError::InvalidInput {
                        operation: "build_pointwise_graph",
                        message: "graph stage belongs to another CUDA context".into(),
                    });
                }
                Ok(stage.map.arguments(stage.buffers))
            })
            .collect::<Result<Vec<_>, _>>()?;
        let kernels = stages
            .iter()
            .zip(&args)
            .map(|(stage, args)| CudaKernelStage {
                function: stage.map.function,
                grid: [stage.map.blocks, 1, 1],
                block: [stage.map.block_threads, 1, 1],
                shared_bytes: 0,
                arguments: args,
                predecessors: stage.predecessors,
            })
            .collect::<Vec<_>>();
        unsafe { self.build_kernel_graph(&kernels) }
    }
}

impl CudaMap<'_> {
    pub fn workspace_bytes(&self) -> usize {
        self.workspace_bytes
    }

    fn arguments(&self, buffers: &CudaMapBuffers) -> [CudaKernelArgument; 5] {
        [
            CudaKernelArgument::Address(buffers.inputs),
            CudaKernelArgument::Address(buffers.results),
            CudaKernelArgument::Address(buffers.workspace),
            CudaKernelArgument::Address(buffers.status),
            CudaKernelArgument::Unsigned(self.worlds),
        ]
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
    ) -> Result<(), CudaError> {
        if self.blocks == 0 {
            return Ok(());
        }
        let values = self.arguments(buffers);
        let mut arguments: [_; 5] = std::array::from_fn(|index| values[index].pointer());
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

fn thread_grid(processors: u32, limit: u32, threads: u32) -> Option<u32> {
    let blocks = limit.checked_div(threads)?.checked_mul(processors)?;
    (blocks > 0 && threads <= 1024).then_some(blocks)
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
    fn logical_grid_counts_whole_blocks_per_processor() {
        assert_eq!(thread_grid(82, 1536, 256), Some(492));
        assert_eq!(thread_grid(82, 1536, 1024), Some(82));
        assert_eq!(thread_grid(0, 1536, 256), None);
        assert_eq!(thread_grid(82, 1536, 0), None);
        assert_eq!(thread_grid(82, 1536, 1025), None);
        assert_eq!(thread_grid(u32::MAX, 1536, 256), None);
    }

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
