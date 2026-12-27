// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Device GEMM for dense maps and both transposes, with FP32 accumulation
//! and BF16 operands and products at every layer boundary.

use super::{Ptr, Result};
use libloading::Library;
use rumoca_exec_cuda::{CUstream, CudaDriver};
use std::{ffi::c_void, path::Path, ptr};

type Handle = *mut c_void;
type Init = unsafe extern "C" fn(*mut Handle) -> i32;
type Destroy = unsafe extern "C" fn(Handle) -> i32;
type Stream = unsafe extern "C" fn(Handle, Handle) -> i32;
type Workspace = unsafe extern "C" fn(Handle, Handle, usize) -> i32;
type Gemm = unsafe extern "C" fn(
    Handle,
    i32,
    i32,
    i32,
    i32,
    i32,
    *const f32,
    Handle,
    i32,
    i32,
    Handle,
    i32,
    i32,
    *const f32,
    Handle,
    i32,
    i32,
    i32,
    i32,
) -> i32;
const BF16: i32 = 14;
const COMPUTE_32F: i32 = 68;
const DEFAULT: i32 = -1;
const BYTES: usize = 8 * 1024 * 1024;

fn check(status: i32, op: &str) -> Result<()> {
    if status != 0 {
        return Err(format!("{op} failed with cuBLAS status {status}").into());
    }
    Ok(())
}

pub(super) struct Blas {
    _library: Library,
    handle: Handle,
    destroy: Destroy,
    stream: Stream,
    workspace: Workspace,
    gemm: Gemm,
    scratch: Ptr,
}

impl Drop for Blas {
    fn drop(&mut self) {
        // SAFETY: this instance owns the handle and the library is still loaded.
        unsafe { (self.destroy)(self.handle) };
    }
}

#[derive(Clone, Copy)]
pub(super) struct Matrix {
    data: Ptr,
    rows: u32,
    cols: u32,
    transposed: bool,
}

impl Matrix {
    pub(super) fn new(data: Ptr, rows: u32, cols: u32) -> Self {
        Self {
            data,
            rows,
            cols,
            transposed: false,
        }
    }

    pub(super) fn transpose(self) -> Self {
        Self {
            transposed: !self.transposed,
            ..self
        }
    }

    fn shape(self) -> (u32, u32) {
        if self.transposed {
            (self.cols, self.rows)
        } else {
            (self.rows, self.cols)
        }
    }
}

impl Blas {
    /// The caller supplies a trusted NVIDIA cuBLAS 12 or 13 shared object.
    pub(super) fn open(driver: &CudaDriver, path: &Path) -> Result<Self> {
        let scratch = driver.alloc_bytes(BYTES)?;
        // SAFETY: the named CUDA Toolkit symbols have the signatures above.
        // Resolve everything before creating the owned library handle.
        unsafe {
            let library = Library::new(path)?;
            let init = *library.get::<Init>(b"cublasCreate_v2")?;
            let destroy = *library.get::<Destroy>(b"cublasDestroy_v2")?;
            let stream = *library.get::<Stream>(b"cublasSetStream_v2")?;
            let workspace = *library.get::<Workspace>(b"cublasSetWorkspace_v2")?;
            let gemm = *library.get::<Gemm>(b"cublasGemmEx")?;
            let mut handle = ptr::null_mut();
            check(init(&mut handle), "create")?;
            Ok(Self {
                _library: library,
                handle,
                destroy,
                stream,
                workspace,
                gemm,
                scratch,
            })
        }
    }

    pub(super) fn bind(&self, stream: CUstream) -> Result<()> {
        // SAFETY: graph capture serializes calls and owns the stream. Setting
        // the stream drops the old workspace binding, so set workspace last.
        unsafe {
            check((self.stream)(self.handle, stream.as_raw()), "stream")?;
            check(
                (self.workspace)(self.handle, self.scratch as Handle, BYTES),
                "workspace",
            )
        }
    }

    /// Inputs and destination must be disjoint device allocations with the
    /// given shapes, resident until the captured graph finishes.
    pub(super) unsafe fn product(&self, a: Matrix, b: Matrix, out: Matrix) -> Result<()> {
        let (m, k) = a.shape();
        let (inner, n) = b.shape();
        if k != inner || out.transposed || out.shape() != (m, n) {
            return Err("incompatible dense actor product".into());
        }
        // SAFETY: compute (AB)^T = B^T A^T in column-major storage. All
        // leading dimensions are the original packed row widths. The driver
        // copies host scalar parameters at submission with this handle mode.
        unsafe {
            check(
                (self.gemm)(
                    self.handle,
                    b.transposed.into(),
                    a.transposed.into(),
                    n.try_into()?,
                    m.try_into()?,
                    k.try_into()?,
                    &1.0,
                    b.data as Handle,
                    BF16,
                    b.cols.try_into()?,
                    a.data as Handle,
                    BF16,
                    a.cols.try_into()?,
                    &0.0,
                    out.data as Handle,
                    BF16,
                    out.cols.try_into()?,
                    COMPUTE_32F,
                    DEFAULT,
                ),
                "BF16 matrix product",
            )
        }
    }
}
