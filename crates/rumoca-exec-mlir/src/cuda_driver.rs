//! Bind MLIR's GPU entry points to the CUDA execution runtime.

use crate::{error::MlirError, gpu_blob::GpuCompiledBlob};
use rumoca_ir_solve::SolveRealFormat;
use std::ffi::c_void;
use std::ops::Deref;

pub use rumoca_exec_cuda::{
    CUdeviceptr, CUfunction, CUmodule, CUstream, CudaGraph, CudaKernelArgument, CudaKernelStage,
    CudaMap, CudaMapBuffers, CudaMapEntry, CudaMapGraphStage, CudaPackedGather, DeviceReal,
    PackedGatherBatch, PackedGatherEntry,
};

/// A loaded kernel and the real it computes in, as its blob issued it.
#[derive(Clone, Copy)]
pub struct GpuKernel {
    func: CUfunction,
    real_format: SolveRealFormat,
}

impl GpuKernel {
    pub fn real_format(&self) -> SolveRealFormat {
        self.real_format
    }

    /// The kernel, for a caller whose buffers are binary64. A binary32 kernel
    /// is refused before any driver work, so its buffers are never misread.
    pub fn require_binary64(&self, operation: &'static str) -> Result<CUfunction, MlirError> {
        require_binary64(self.real_format, operation)?;
        Ok(self.func)
    }
}

fn require_binary64(
    real_format: SolveRealFormat,
    operation: &'static str,
) -> Result<(), MlirError> {
    match real_format {
        SolveRealFormat::Binary64 => Ok(()),
        SolveRealFormat::Binary32 => Err(MlirError::InvalidInput {
            operation,
            message: "batch Euler runs binary64 kernels and buffers; this kernel is Binary32 \
                          (accumulating state in binary32 belongs to the state-update card)"
                .to_string(),
        }),
    }
}

pub struct EvalDerivativeLaunch {
    pub func: CUfunction,
    pub d_y: CUdeviceptr,
    pub len_y: i64,
    pub d_p: CUdeviceptr,
    pub len_p: i64,
    pub t: f64,
    pub d_out: CUdeviceptr,
    pub len_out: i64,
    pub stream: CUstream,
}

pub struct CudaDriver(rumoca_exec_cuda::CudaDriver);

impl Deref for CudaDriver {
    type Target = rumoca_exec_cuda::CudaDriver;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl CudaDriver {
    pub fn new() -> Result<Self, MlirError> {
        Ok(Self(rumoca_exec_cuda::CudaDriver::new()?))
    }

    /// The kernel `blob` names in `module`, carrying the real the blob issued.
    ///
    /// Coverage exemption: it needs `libcuda` and a GPU, which no CI runner has;
    /// suite_mlir's `gpu_cuda_models` runs it on a GPU host and skips elsewhere.
    #[cfg_attr(coverage_nightly, coverage(off))]
    pub fn kernel(&self, module: CUmodule, blob: &GpuCompiledBlob) -> Result<GpuKernel, MlirError> {
        Ok(GpuKernel {
            func: self.get_function(module, &blob.entry_point)?,
            real_format: blob.real_format,
        })
    }

    /// Launch the `eval_derivative` kernel (expanded memref descriptor ABI, 16 args).
    ///
    /// The kernel signature (after MLIR lowering) is:
    ///   `(y_alloc, y_align, y_off, y_size, y_stride,
    ///     p_alloc, p_align, p_off, p_size, p_stride,
    ///     t,
    ///     out_alloc, out_align, out_off, out_size, out_stride)`
    /// We pass device pointers as u64 with stride=1, offset=0.
    pub fn launch_eval_derivative(&self, launch: EvalDerivativeLaunch) -> Result<(), MlirError> {
        let EvalDerivativeLaunch {
            func,
            d_y,
            len_y,
            d_p,
            len_p,
            t,
            d_out,
            len_out,
            stream,
        } = launch;
        let zero: i64 = 0;
        let one: i64 = 1;
        // We need stable stack addresses for each argument.
        let args: [*mut c_void; 16] = [
            &d_y as *const _ as *mut c_void,
            &d_y as *const _ as *mut c_void,
            &zero as *const _ as *mut c_void,
            &len_y as *const _ as *mut c_void,
            &one as *const _ as *mut c_void,
            &d_p as *const _ as *mut c_void,
            &d_p as *const _ as *mut c_void,
            &zero as *const _ as *mut c_void,
            &len_p as *const _ as *mut c_void,
            &one as *const _ as *mut c_void,
            &t as *const _ as *mut c_void,
            &d_out as *const _ as *mut c_void,
            &d_out as *const _ as *mut c_void,
            &zero as *const _ as *mut c_void,
            &len_out as *const _ as *mut c_void,
            &one as *const _ as *mut c_void,
        ];
        let mut args = args; // make mutable for the void** cast
        Ok(unsafe {
            self.enqueue_kernel(
                func,
                [1, 1, 1],
                [1, 1, 1],
                stream,
                &mut args,
                "cuLaunchKernel",
            )
        }?)
    }

    /// Launch the `euler_update_kernel` — one thread per state element.
    ///
    /// Kernel signature: `(y: ptr, xdot: ptr, dt: f64, n: i64)`
    ///   - `d_y`:   device buffer to update in-place (`y[i] += dt * xdot[i]`)
    ///   - `d_xdot`: device buffer with derivatives (read-only)
    ///   - `dt`:    step size (scalar, by value)
    ///   - `n`:     number of state elements
    ///
    /// Thread layout: `blockDim.x = 256`, `gridDim.x = ceil(n / 256)`.
    pub fn launch_euler_update(
        &self,
        func: CUfunction,
        d_y: CUdeviceptr,
        d_xdot: CUdeviceptr,
        dt: f64,
        n: i64,
        stream: CUstream,
    ) -> Result<(), MlirError> {
        const BLOCK: u32 = 256;
        let grid: u32 = (n as u32).div_ceil(BLOCK);
        let args: [*mut c_void; 4] = [
            &d_y as *const _ as *mut c_void,
            &d_xdot as *const _ as *mut c_void,
            &dt as *const _ as *mut c_void,
            &n as *const _ as *mut c_void,
        ];
        let mut args = args;
        Ok(unsafe {
            self.enqueue_kernel(
                func,
                [grid, 1, 1],
                [BLOCK, 1, 1],
                stream,
                &mut args,
                "cuLaunchKernel(euler_update)",
            )
        }?)
    }
}

#[cfg(test)]
mod kernel_format_tests {
    use super::*;

    #[test]
    fn a_binary64_caller_refuses_a_binary32_kernel() {
        assert!(require_binary64(SolveRealFormat::Binary64, "batch").is_ok());
        let error = require_binary64(SolveRealFormat::Binary32, "batch").unwrap_err();
        assert!(
            error.to_string().contains("this kernel is Binary32"),
            "{error}"
        );
    }
}
