// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Device GEMM for dense maps and both transposes, with FP32 accumulation
//! and an explicit storage type for every matrix.

pub(super) mod geometry;

use super::{Ptr, Result};
use geometry::Geometry;
use libloading::Library;
use rumoca_exec_cuda::{CUstream, CudaDriver};
use std::{ffi::c_void, path::Path, ptr};

pub(super) type Handle = *mut c_void;
pub(super) type Init = unsafe extern "C" fn(*mut Handle) -> i32;
type Math = unsafe extern "C" fn(Handle, i32) -> i32;
pub(super) type Destroy = unsafe extern "C" fn(Handle) -> i32;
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
type BatchGemm = unsafe extern "C" fn(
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
    i64,
    Handle,
    i32,
    i32,
    i64,
    *const f32,
    Handle,
    i32,
    i32,
    i64,
    i32,
    i32,
    i32,
) -> i32;
pub(super) const BF16: i32 = 14;
pub(super) const COMPUTE_32F: i32 = 68;
// cublasMath_t. An FP32 compute type alone permits split-K reductions
// in the BF16 destination type, losing the partial sums before the join.
const DISALLOW_REDUCED_PRECISION_REDUCTION: i32 = 16;
const DEFAULT: i32 = -1;
pub(super) const BYTES: usize = 8 * 1024 * 1024;

pub(super) fn check(status: i32, op: &str) -> Result<()> {
    if status != 0 {
        return Err(format!("{op} failed with cuBLAS status {status}").into());
    }
    Ok(())
}

pub(crate) struct Blas {
    _library: Library,
    handle: Handle,
    destroy: Destroy,
    stream: Stream,
    workspace: Workspace,
    gemm: Gemm,
    batched: BatchGemm,
    pub(super) scratch: Ptr,
}

impl Drop for Blas {
    fn drop(&mut self) {
        // SAFETY: this instance owns the handle and the library is still loaded.
        unsafe { (self.destroy)(self.handle) };
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum Storage {
    Bfloat,
    Float,
}

impl Storage {
    fn cuda(self) -> i32 {
        match self {
            Self::Bfloat => BF16,
            Self::Float => 0, // CUDA_R_32F
        }
    }
    pub(super) fn bytes(self) -> u64 {
        match self {
            Self::Bfloat => 2,
            Self::Float => 4,
        }
    }
}

#[derive(Clone, Copy)]
pub(super) struct Matrix {
    pub(super) data: Ptr,
    pub(super) rows: u32,
    pub(super) cols: u32,
    pub(super) transposed: bool,
    pub(super) storage: Storage,
}

impl Matrix {
    pub(super) fn new(data: Ptr, rows: u32, cols: u32) -> Self {
        Self {
            data,
            rows,
            cols,
            transposed: false,
            storage: Storage::Bfloat,
        }
    }

    pub(super) fn stored(mut self, storage: Storage) -> Self {
        self.storage = storage;
        self
    }

    pub(super) fn transpose(self) -> Self {
        Self {
            transposed: !self.transposed,
            ..self
        }
    }

    pub(super) fn shape(self) -> (u32, u32) {
        if self.transposed {
            (self.cols, self.rows)
        } else {
            (self.rows, self.cols)
        }
    }
}

impl Blas {
    /// The caller supplies a trusted NVIDIA cuBLAS 12 or 13 shared object.
    pub(crate) fn open(
        driver: &CudaDriver,
        path: &Path,
        require_fp32_partials: bool,
    ) -> Result<Self> {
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
            let batched = *library.get::<BatchGemm>(b"cublasGemmStridedBatchedEx")?;
            let math = *library.get::<Math>(b"cublasSetMathMode")?;
            let mut handle = ptr::null_mut();
            check(init(&mut handle), "create")?;
            let blas = Self {
                _library: library,
                handle,
                destroy,
                stream,
                workspace,
                gemm,
                batched,
                scratch,
            };
            if require_fp32_partials {
                check(
                    math(handle, DISALLOW_REDUCED_PRECISION_REDUCTION),
                    "FP32 partial sums",
                )?;
            }
            Ok(blas)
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
        let Geometry { m, n, k, .. } = Geometry::check([a, b, out])?;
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
                    b.storage.cuda(),
                    b.cols.try_into()?,
                    a.data as Handle,
                    a.storage.cuda(),
                    a.cols.try_into()?,
                    &0.0,
                    out.data as Handle,
                    out.storage.cuda(),
                    out.cols.try_into()?,
                    COMPUTE_32F,
                    DEFAULT,
                ),
                "dense matrix product",
            )
        }
    }

    /// All batches occupy disjoint consecutive spans of the same shape.
    pub(super) unsafe fn grouped(&self, [a, b, out]: [Matrix; 3], count: u32) -> Result<()> {
        if count == 1 {
            // SAFETY: the caller established lifetimes for all three matrices.
            return unsafe { self.product(a, b, out) };
        }
        let Geometry { m, n, k, .. } = Geometry::check_batch([a, b, out], count)?;
        let stride = |x: Matrix| i64::from(x.rows) * i64::from(x.cols);
        // SAFETY: Geometry checks the complete packed spans, including every
        // partial result. As in product, all strides are in elements.
        unsafe {
            check(
                (self.batched)(
                    self.handle,
                    b.transposed.into(),
                    a.transposed.into(),
                    n.try_into()?,
                    m.try_into()?,
                    k.try_into()?,
                    &1.0,
                    b.data as Handle,
                    b.storage.cuda(),
                    b.cols.try_into()?,
                    stride(b),
                    a.data as Handle,
                    a.storage.cuda(),
                    a.cols.try_into()?,
                    stride(a),
                    &0.0,
                    out.data as Handle,
                    out.storage.cuda(),
                    out.cols.try_into()?,
                    stride(out),
                    count.try_into()?,
                    COMPUTE_32F,
                    DEFAULT,
                ),
                "batched dense matrix product",
            )
        }
    }
}
