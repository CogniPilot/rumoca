//! CUDA Driver API loaded at runtime via libloading.
//!
//! Opens `libcuda.so.1` and resolves only the symbols we need.  No CUDA SDK
//! or compile-time link against libcuda is required — fails gracefully at
//! runtime with `CudaError::ToolNotFound` when the library is absent.

#![allow(unsafe_code)]
#![cfg_attr(coverage_nightly, feature(coverage_attribute))]

mod cubin;
mod error;
mod external;
mod frames;
mod graph;
mod graph_timer;
mod packed_gather;
mod pinned;
mod pointwise_map;
mod stage_pair;
mod symbols;

pub use error::CudaError;
pub use frames::{CudaFramePool, CudaFrameUse};
pub use graph::{
    CudaBufferGraph, CudaGraph, CudaGraphSection, CudaGraphStage, CudaKernelArgument,
    CudaKernelStage, CudaWhileGraph, CudaWhileSection,
};
pub use graph_timer::{CudaGraphTimer, CudaSequence, CudaSubmissionCost};
pub use packed_gather::{CudaPackedGather, PackedGatherBatch, PackedGatherEntry};
pub use pinned::{MappedBytes, PinnedBytes};
pub use pointwise_map::{
    CudaKernelResources, CudaMap, CudaMapBuffers, CudaMapEntry, CudaMapGraphStage, CudaSmLimits,
};
pub use stage_pair::{CudaStagePair, StagePairBuffers};

use std::cell::RefCell;
use std::ffi::{CString, c_void};
use std::num::NonZeroU32;
use std::path::Path;

pub type CUresult = i32;
pub type CUdevice = i32;
pub type CUdeviceptr = u64;
type CUcontext = *mut c_void;
type CUmoduleRaw = *mut c_void;
type CUfunctionRaw = *mut c_void;
type CUstreamRaw = *mut c_void;

#[derive(Clone, Copy)]
pub struct CUmodule(CUmoduleRaw);

#[derive(Clone, Copy)]
pub struct CUfunction(CUfunctionRaw);

#[derive(Clone, Copy)]
pub struct CUstream(CUstreamRaw);

impl CUstream {
    pub const fn null() -> Self {
        Self(std::ptr::null_mut())
    }

    /// Native stream handle for device libraries that enqueue into this context.
    pub const fn as_raw(self) -> *mut c_void {
        self.0
    }
}

/// A real a device buffer holds: binary32 or binary64. Byte counts come from
/// `size_of`, so a copy moves exactly the slice it is given.
pub trait DeviceReal: Copy {}
impl DeviceReal for f32 {}
impl DeviceReal for f64 {}

pub const CUDA_SUCCESS: CUresult = 0;

type FnCuInit = unsafe extern "C" fn(u32) -> CUresult;
type FnCuDeviceGet = unsafe extern "C" fn(*mut CUdevice, i32) -> CUresult;
type FnCuDeviceGetAttribute = unsafe extern "C" fn(*mut i32, i32, CUdevice) -> CUresult;
type FnCuOccupancy = unsafe extern "C" fn(*mut i32, CUfunctionRaw, i32, usize) -> CUresult;
type FnCuPotentialBlockSize = unsafe extern "C" fn(
    *mut i32,
    *mut i32,
    CUfunctionRaw,
    Option<unsafe extern "C" fn(i32) -> usize>,
    usize,
    i32,
) -> CUresult;
type FnCuCtxCreate = unsafe extern "C" fn(*mut CUcontext, u32, CUdevice) -> CUresult;
type FnCuCtxPush = unsafe extern "C" fn(CUcontext) -> CUresult;
type FnCuCtxPop = unsafe extern "C" fn(*mut CUcontext) -> CUresult;
type FnCuCtxDestroy = unsafe extern "C" fn(CUcontext) -> CUresult;
type FnCuModuleLoadData = unsafe extern "C" fn(*mut CUmoduleRaw, *const c_void) -> CUresult;
type FnCuModuleGetFunction =
    unsafe extern "C" fn(*mut CUfunctionRaw, CUmoduleRaw, *const i8) -> CUresult;
type FnCuMemGetInfo = unsafe extern "C" fn(*mut usize, *mut usize) -> CUresult;
type FnCuMemAlloc = unsafe extern "C" fn(*mut CUdeviceptr, usize) -> CUresult;
type FnCuMemcpyHtoD = unsafe extern "C" fn(CUdeviceptr, *const c_void, usize) -> CUresult;
type FnCuMemcpyDtoH = unsafe extern "C" fn(*mut c_void, CUdeviceptr, usize) -> CUresult;
type FnCuMemFree = unsafe extern "C" fn(CUdeviceptr) -> CUresult;
type FnCuLaunchKernel = unsafe extern "C" fn(
    CUfunctionRaw,
    u32,
    u32,
    u32, // grid dims
    u32,
    u32,
    u32, // block dims
    u32,
    CUstreamRaw,
    *mut *mut c_void,
    *mut *mut c_void,
) -> CUresult;
type FnCuCtxSynchronize = unsafe extern "C" fn() -> CUresult;
type FnCuStreamCreate = unsafe extern "C" fn(*mut CUstreamRaw, u32) -> CUresult;
type FnCuStreamSynchronize = unsafe extern "C" fn(CUstreamRaw) -> CUresult;
type FnCuStreamDestroy = unsafe extern "C" fn(CUstreamRaw) -> CUresult;

/// Holds the dynamically-loaded CUDA driver library and all resolved symbols.
pub struct CudaDriver {
    _lib: libloading::Library,
    calibration: RefCell<Option<graph_timer::Calibration>>,
    stack_limit: Option<NonZeroU32>,
    cu_module_load_data: FnCuModuleLoadData,
    cu_module_get_function: FnCuModuleGetFunction,
    cu_mem_info: FnCuMemGetInfo,
    cu_mem_alloc: FnCuMemAlloc,
    cu_memcpy_h2d: FnCuMemcpyHtoD,
    cu_memcpy_d2h: FnCuMemcpyDtoH,
    cu_mem_free: FnCuMemFree,
    cu_launch_kernel: FnCuLaunchKernel,
    cu_ctx_synchronize: FnCuCtxSynchronize,
    cu_stream_create: FnCuStreamCreate,
    cu_stream_synchronize: FnCuStreamSynchronize,
    cu_stream_destroy: FnCuStreamDestroy,
    ctx: CUcontext,
    device: CUdevice,
    device_attribute: FnCuDeviceGetAttribute,
    occupancy: FnCuOccupancy,
    potential_block_size: FnCuPotentialBlockSize,
    push_context: FnCuCtxPush,
    pop_context: FnCuCtxPop,
    shared: Option<external::SharedContext>,
    destroy_context: FnCuCtxDestroy,
}

impl CudaDriver {
    /// Open `libcuda.so.1`, initialise CUDA, and create a context on device 0.
    pub fn new() -> Result<Self, CudaError> {
        Self::open(None)
    }

    fn open(stream: Option<CUstreamRaw>) -> Result<Self, CudaError> {
        let lib = unsafe { libloading::Library::new("libcuda.so.1") }.map_err(|e| {
            CudaError::ToolNotFound {
                tool: "libcuda.so.1",
                source: std::io::Error::new(std::io::ErrorKind::NotFound, e.to_string()),
            }
        })?;

        macro_rules! sym {
            ($name:expr, $ty:ty) => {{
                let s: libloading::Symbol<$ty> = unsafe { lib.get($name) }.map_err(|e| {
                    CudaError::MissingSymbol(format!(
                        "{}: {e}",
                        std::str::from_utf8($name).unwrap_or("?")
                    ))
                })?;
                *s
            }};
        }

        let cu_init: FnCuInit = sym!(b"cuInit\0", FnCuInit);
        let cu_device_get: FnCuDeviceGet = sym!(b"cuDeviceGet\0", FnCuDeviceGet);
        let device_attribute = sym!(b"cuDeviceGetAttribute\0", FnCuDeviceGetAttribute);
        let occupancy = sym!(
            b"cuOccupancyMaxActiveBlocksPerMultiprocessor\0",
            FnCuOccupancy
        );
        let potential_block_size = sym!(
            b"cuOccupancyMaxPotentialBlockSize\0",
            FnCuPotentialBlockSize
        );
        let cu_ctx_create: FnCuCtxCreate = sym!(b"cuCtxCreate_v2\0", FnCuCtxCreate);

        let push_context = sym!(b"cuCtxPushCurrent_v2\0", FnCuCtxPush);
        let pop_context = sym!(b"cuCtxPopCurrent_v2\0", FnCuCtxPop);
        let destroy_context = sym!(b"cuCtxDestroy_v2\0", FnCuCtxDestroy);
        let cu_module_load_data = sym!(b"cuModuleLoadData\0", FnCuModuleLoadData);
        let cu_module_get_function = sym!(b"cuModuleGetFunction\0", FnCuModuleGetFunction);
        let cu_mem_info = sym!(b"cuMemGetInfo_v2\0", FnCuMemGetInfo);
        let cu_mem_alloc = sym!(b"cuMemAlloc_v2\0", FnCuMemAlloc);
        let cu_memcpy_h2d = sym!(b"cuMemcpyHtoD_v2\0", FnCuMemcpyHtoD);
        let cu_memcpy_d2h = sym!(b"cuMemcpyDtoH_v2\0", FnCuMemcpyDtoH);
        let cu_mem_free = sym!(b"cuMemFree_v2\0", FnCuMemFree);
        let cu_launch_kernel = sym!(b"cuLaunchKernel\0", FnCuLaunchKernel);
        let cu_ctx_synchronize = sym!(b"cuCtxSynchronize\0", FnCuCtxSynchronize);
        let cu_stream_create = sym!(b"cuStreamCreate\0", FnCuStreamCreate);
        let cu_stream_synchronize = sym!(b"cuStreamSynchronize\0", FnCuStreamSynchronize);
        let cu_stream_destroy = sym!(b"cuStreamDestroy\0", FnCuStreamDestroy);

        cuda_check(unsafe { cu_init(0) }, "cuInit")?;

        let mut device: CUdevice = 0;
        let (shared, ctx) = if let Some(raw) = stream {
            let (shared, ctx) = external::SharedContext::new(&lib, raw)?;
            let get_device = sym!(b"cuCtxGetDevice\0", external::Device);
            cuda_check(unsafe { push_context(ctx) }, "cuCtxPushCurrent")?;
            let guard = CurrentContext(pop_context);
            cuda_check(unsafe { get_device(&mut device) }, "cuCtxGetDevice")?;
            guard.restore()?;
            (Some(shared), ctx)
        } else {
            cuda_check(unsafe { cu_device_get(&mut device, 0) }, "cuDeviceGet")?;
            let mut ctx: CUcontext = std::ptr::null_mut();
            cuda_check(unsafe { cu_ctx_create(&mut ctx, 0, device) }, "cuCtxCreate")?;
            (None, ctx)
        };

        Ok(Self {
            _lib: lib,
            calibration: RefCell::new(None),
            stack_limit: None,
            cu_module_load_data,
            cu_module_get_function,
            cu_mem_info,
            cu_mem_alloc,
            cu_memcpy_h2d,
            cu_memcpy_d2h,
            cu_mem_free,
            cu_launch_kernel,
            cu_ctx_synchronize,
            cu_stream_create,
            cu_stream_synchronize,
            cu_stream_destroy,
            ctx,
            device,
            device_attribute,
            occupancy,
            potential_block_size,
            push_context,
            pop_context,
            shared,
            destroy_context,
        })
    }

    /// Free bytes on the current device, including the effects of other processes.
    /// Call outside timed regions since the driver may synchronize.
    pub fn free_device_bytes(&self) -> Result<usize, CudaError> {
        let (mut free, mut total) = (0, 0);
        // SAFETY: v2 writes two size_t values through live, disjoint pointers.
        cuda_check(
            unsafe { (self.cu_mem_info)(&mut free, &mut total) },
            "cuMemGetInfo",
        )?;
        Ok(free)
    }

    pub fn restore_previous_context(&self) -> Result<(), CudaError> {
        cuda_check(
            unsafe { (self.pop_context)(&mut std::ptr::null_mut()) },
            "cuCtxPopCurrent",
        )
    }

    pub fn in_context<T, E: From<CudaError>>(
        &self,
        work: impl FnOnce() -> Result<T, E>,
    ) -> Result<T, E> {
        cuda_check(unsafe { (self.push_context)(self.ctx) }, "cuCtxPushCurrent")?;
        let guard = CurrentContext(self.pop_context);
        let value = work()?;
        guard.restore()?;
        Ok(value)
    }

    /// Load a PTX blob (null-terminated text) and return the module handle.
    pub fn load_ptx(&self, ptx: &[u8]) -> Result<CUmodule, CudaError> {
        // cuModuleLoadData requires a null-terminated string.
        let mut ptx_with_nul = ptx.to_vec();
        if ptx_with_nul.last() != Some(&0) {
            ptx_with_nul.push(0);
        }
        let mut module: CUmoduleRaw = std::ptr::null_mut();
        cuda_check(
            unsafe {
                (self.cu_module_load_data)(&mut module, ptx_with_nul.as_ptr() as *const c_void)
            },
            "cuModuleLoadData",
        )?;
        Ok(self.loaded_module(module))
    }

    /// Require every kernel in subsequently loaded cubins to fit this per-thread
    /// budget, including any compiled helper call stack reported by the linker.
    #[must_use]
    pub fn with_cubin_stack_limit(mut self, bytes: NonZeroU32) -> Self {
        self.stack_limit = Some(bytes);
        self
    }

    /// Load an assembled CUDA image for this device without driver-side PTX JIT.
    pub fn load_cubin(&self, path: &Path) -> Result<CUmodule, CudaError> {
        self.load_image(path, None)
    }

    /// Allow a pinned, single-entry baseline to reproduce a historical launch.
    /// A different symbol or an additional entry retains the normal budget.
    pub fn load_cubin_or_baseline(&self, path: &Path, entry: &str) -> Result<CUmodule, CudaError> {
        self.load_image(path, Some(entry))
    }

    fn load_image(&self, path: &Path, baseline: Option<&str>) -> Result<CUmodule, CudaError> {
        if let Some(limit) = self.stack_limit {
            let image = std::fs::read(path).map_err(|err| CudaError::InvalidInput {
                operation: "load cubin",
                message: format!("{}: {err}", path.display()),
            })?;
            let usage = cubin::check_image(&image, limit.get(), baseline)?;
            println!(
                "CUDA stack {}: {} entries, peak {} B/thread ({})",
                path.display(),
                usage.entries,
                usage.max_bytes,
                usage.largest
            );
            // Load the exact bytes inspected above, even if the path changes.
            return self.in_context(|| {
                let mut module = std::ptr::null_mut();
                cuda_check(
                    unsafe { (self.cu_module_load_data)(&mut module, image.as_ptr().cast()) },
                    "cuModuleLoadData",
                )?;
                Ok(self.loaded_module(module))
            });
        }
        type Load = unsafe extern "C" fn(*mut CUmoduleRaw, *const i8) -> CUresult;
        let path = CString::new(path.as_os_str().as_encoded_bytes()).map_err(|error| {
            CudaError::InvalidInput {
                operation: "cuModuleLoad",
                message: format!("CUDA module path contains an interior NUL byte: {error}"),
            }
        })?;
        let load: libloading::Symbol<'_, Load> = unsafe { self._lib.get(b"cuModuleLoad\0") }
            .map_err(|error| CudaError::MissingSymbol(format!("cuModuleLoad: {error}")))?;
        self.in_context(|| {
            let mut module = std::ptr::null_mut();
            cuda_check(unsafe { load(&mut module, path.as_ptr()) }, "cuModuleLoad")?;
            Ok(self.loaded_module(module))
        })
    }

    /// Resolve a kernel function by name within a loaded module.
    pub fn get_function(&self, module: CUmodule, name: &str) -> Result<CUfunction, CudaError> {
        let cname = CString::new(name).map_err(|err| CudaError::InvalidInput {
            operation: symbols::GET_FUNCTION,
            message: format!("kernel name contains an interior NUL byte: {err}"),
        })?;
        let mut func: CUfunctionRaw = std::ptr::null_mut();
        cuda_check(
            unsafe { (self.cu_module_get_function)(&mut func, module.0, cname.as_ptr()) },
            symbols::GET_FUNCTION,
        )
        .map_err(|mut error| {
            if let CudaError::ToolFailed { stderr, .. } = &mut error {
                stderr.push_str(&format!(" looking up {name}"));
            }
            error
        })?;
        Ok(CUfunction(func))
    }

    /// Resolve the address and byte size of a device global in a loaded module.
    pub fn module_global(
        &self,
        module: CUmodule,
        name: &str,
    ) -> Result<(CUdeviceptr, usize), CudaError> {
        type Lookup =
            unsafe extern "C" fn(*mut CUdeviceptr, *mut usize, CUmoduleRaw, *const i8) -> CUresult;
        let name = CString::new(name).map_err(|error| CudaError::InvalidInput {
            operation: symbols::GET_GLOBAL,
            message: format!("CUDA global name contains an interior NUL byte: {error}"),
        })?;
        let lookup: libloading::Symbol<'_, Lookup> = unsafe {
            self._lib.get(b"cuModuleGetGlobal_v2\0")
        }
        .map_err(|error| CudaError::MissingSymbol(format!("cuModuleGetGlobal_v2: {error}")))?;
        self.in_context(|| {
            let mut address = 0;
            let mut bytes = 0;
            cuda_check(
                unsafe { lookup(&mut address, &mut bytes, module.0, name.as_ptr()) },
                symbols::GET_GLOBAL,
            )?;
            Ok((address, bytes))
        })
    }

    /// Allocate `n` values of `T` on the device and return the device pointer.
    ///
    /// Coverage exemption: it needs `libcuda` and a GPU, which no CI runner has;
    /// suite_mlir's `gpu_cuda_models` runs it on a GPU host and skips elsewhere.
    #[cfg_attr(coverage_nightly, coverage(off))]
    pub fn alloc<T: DeviceReal>(&self, n: usize) -> Result<CUdeviceptr, CudaError> {
        let bytes =
            n.checked_mul(std::mem::size_of::<T>())
                .ok_or_else(|| CudaError::InvalidInput {
                    operation: "cuMemAlloc",
                    message: format!("allocation length {n} overflows byte count"),
                })?;
        self.alloc_bytes(bytes)
    }

    /// Allocate a workspace or ABI buffer whose layout is measured in bytes.
    pub fn alloc_bytes(&self, bytes: usize) -> Result<CUdeviceptr, CudaError> {
        let mut ptr: CUdeviceptr = 0;
        cuda_check(
            unsafe { (self.cu_mem_alloc)(&mut ptr, bytes) },
            "cuMemAlloc",
        )?;
        if let Some(shared) = &self.shared {
            shared.track(ptr);
        }
        Ok(ptr)
    }

    /// Copy a host slice to device memory.
    ///
    /// Coverage exemption: it needs `libcuda` and a GPU, which no CI runner has;
    /// suite_mlir's `gpu_cuda_models` runs it on a GPU host and skips elsewhere.
    #[cfg_attr(coverage_nightly, coverage(off))]
    pub fn copy_h2d<T: DeviceReal>(&self, dst: CUdeviceptr, src: &[T]) -> Result<(), CudaError> {
        self.copy_h2d_slice(dst, src)
    }

    /// Upload bytes from the runtime's buffer ABI.
    pub fn copy_bytes_h2d(&self, dst: CUdeviceptr, src: &[u8]) -> Result<(), CudaError> {
        self.copy_h2d_slice(dst, src)
    }

    fn copy_h2d_slice<T>(&self, dst: CUdeviceptr, src: &[T]) -> Result<(), CudaError> {
        cuda_check(
            unsafe {
                (self.cu_memcpy_h2d)(
                    dst,
                    src.as_ptr() as *const c_void,
                    std::mem::size_of_val(src),
                )
            },
            "cuMemcpyHtoD",
        )?;
        Ok(())
    }

    /// Copy device memory to a host slice.
    ///
    /// Coverage exemption: it needs `libcuda` and a GPU, which no CI runner has;
    /// suite_mlir's `gpu_cuda_models` runs it on a GPU host and skips elsewhere.
    #[cfg_attr(coverage_nightly, coverage(off))]
    pub fn copy_d2h<T: DeviceReal>(
        &self,
        dst: &mut [T],
        src: CUdeviceptr,
    ) -> Result<(), CudaError> {
        self.copy_d2h_slice(dst, src)
    }

    /// Download bytes from the runtime's buffer ABI.
    pub fn copy_bytes_d2h(&self, dst: &mut [u8], src: CUdeviceptr) -> Result<(), CudaError> {
        self.copy_d2h_slice(dst, src)
    }

    fn copy_d2h_slice<T>(&self, dst: &mut [T], src: CUdeviceptr) -> Result<(), CudaError> {
        cuda_check(
            unsafe {
                (self.cu_memcpy_d2h)(
                    dst.as_mut_ptr() as *mut c_void,
                    src,
                    std::mem::size_of_val(dst),
                )
            },
            "cuMemcpyDtoH",
        )?;
        Ok(())
    }

    /// Free a device allocation.
    pub fn free(&self, ptr: CUdeviceptr) -> Result<(), CudaError> {
        cuda_check(unsafe { (self.cu_mem_free)(ptr) }, "cuMemFree")?;
        if let Some(shared) = &self.shared {
            shared.forget(ptr);
        }
        Ok(())
    }

    /// Enqueue a kernel with arguments laid out according to its native ABI.
    ///
    /// # Safety
    /// Each argument must point to initialized storage with the size and
    /// alignment the loaded kernel expects. The current context, function,
    /// stream and any device pointers must remain valid through execution.
    pub unsafe fn enqueue_kernel(
        &self,
        function: CUfunction,
        grid: [u32; 3],
        block: [u32; 3],
        stream: CUstream,
        arguments: &mut [*mut c_void],
        operation: &'static str,
    ) -> Result<(), CudaError> {
        cuda_check(
            unsafe {
                (self.cu_launch_kernel)(
                    function.0,
                    grid[0],
                    grid[1],
                    grid[2],
                    block[0],
                    block[1],
                    block[2],
                    0,
                    stream.0,
                    arguments.as_mut_ptr(),
                    std::ptr::null_mut(),
                )
            },
            operation,
        )
    }

    pub fn synchronize(&self) -> Result<(), CudaError> {
        cuda_check(unsafe { (self.cu_ctx_synchronize)() }, "cuCtxSynchronize")
    }

    pub fn stream_create(&self) -> Result<CUstream, CudaError> {
        let mut stream: CUstreamRaw = std::ptr::null_mut();
        cuda_check(
            unsafe { (self.cu_stream_create)(&mut stream, 0) },
            "cuStreamCreate",
        )?;
        Ok(CUstream(stream))
    }

    pub fn stream_synchronize(&self, stream: CUstream) -> Result<(), CudaError> {
        cuda_check(
            unsafe { (self.cu_stream_synchronize)(stream.0) },
            "cuStreamSynchronize",
        )
    }

    pub fn stream_destroy(&self, stream: CUstream) -> Result<(), CudaError> {
        cuda_check(
            unsafe { (self.cu_stream_destroy)(stream.0) },
            "cuStreamDestroy",
        )
    }
}

struct CurrentContext(FnCuCtxPop);

impl CurrentContext {
    fn restore(self) -> Result<(), CudaError> {
        let pop = self.0;
        std::mem::forget(self);
        cuda_check(unsafe { pop(&mut std::ptr::null_mut()) }, "cuCtxPopCurrent")
    }
}

impl Drop for CurrentContext {
    fn drop(&mut self) {
        unsafe { (self.0)(&mut std::ptr::null_mut()) };
    }
}

impl Drop for CudaDriver {
    fn drop(&mut self) {
        if let Some(shared) = &self.shared {
            let _ = self.in_context::<(), CudaError>(|| {
                shared.release(self);
                Ok(())
            });
        } else {
            unsafe { (self.destroy_context)(self.ctx) };
        }
    }
}

pub fn cuda_check(result: CUresult, op: &'static str) -> Result<(), CudaError> {
    if result == CUDA_SUCCESS {
        Ok(())
    } else {
        Err(CudaError::ToolFailed {
            tool: op,
            code: result,
            stderr: format!("CUDA error code {result}"),
        })
    }
}
