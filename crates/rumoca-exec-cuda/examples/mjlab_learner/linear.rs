// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Runtime bindings to the cuBLAS 12/13 entry points measured on the reference
//! stream. Matrices are row-major, with one row of weights per output.
//! Bind one set of handles to the current CUDA context for graph construction.

use super::{Result, projection::Projection};
use libloading::{Library, Symbol};
use rumoca_exec_cuda::{CUdeviceptr, CUstream};
use std::{ffi::c_void, path::Path, ptr};

// The captured PyTorch handle binds 8 MiB plus 128 KiB. cuBLASLt selects
// its epilogue independently with a smaller algorithm budget.
pub(super) const WORKSPACE: usize = 8 * 1024 * 1024 + 128 * 1024;
const LT_WORKSPACE: usize = 1 << 20;
const CUDA_R_32F: i32 = 0;
const FAST_TF32: i32 = 77;
const TRANSPOSE_A: i32 = 3;
const EPILOGUE: i32 = 7;
const BIAS_POINTER: i32 = 8;
const EPILOGUE_BIAS: i32 = 4;
const MAX_WORKSPACE_BYTES: i32 = 1;
const TF32_TENSOR_OP_MATH: i32 = 3;

type Handle = *mut c_void;
type Create = unsafe extern "C" fn(*mut Handle) -> i32;
type Destroy = unsafe extern "C" fn(Handle) -> i32;
type Set = unsafe extern "C" fn(Handle, i32, *const c_void, usize) -> i32;
type Matrix = unsafe extern "C" fn(*mut Handle, i32, u64, u64, i64) -> i32;
type Operation = unsafe extern "C" fn(*mut Handle, i32, i32) -> i32;
type Select = unsafe extern "C" fn(
    Handle,
    Handle,
    Handle,
    Handle,
    Handle,
    Handle,
    Handle,
    i32,
    *mut Heuristic,
    *mut i32,
) -> i32;
type Matmul = unsafe extern "C" fn(
    Handle,
    Handle,
    *const f32,
    Handle,
    Handle,
    Handle,
    Handle,
    *const f32,
    Handle,
    Handle,
    Handle,
    Handle,
    *const [u64; 8],
    Handle,
    usize,
    Handle,
) -> i32;
type Sgemm = unsafe extern "C" fn(
    Handle,
    i32,
    i32,
    i32,
    i32,
    i32,
    *const f32,
    Handle,
    i32,
    Handle,
    i32,
    *const f32,
    Handle,
    i32,
) -> i32;
type SetStream = unsafe extern "C" fn(Handle, Handle) -> i32;
type SetMath = unsafe extern "C" fn(Handle, i32) -> i32;
type SetWorkspace = unsafe extern "C" fn(Handle, Handle, usize) -> i32;

#[repr(C)]
#[derive(Default)]
struct Heuristic {
    algorithm: [u64; 8],
    workspace_bytes: usize,
    state: i32,
    waves: f32,
    reserved: [i32; 4],
}

fn check(status: i32, operation: &str) -> Result<()> {
    if status != 0 {
        return Err(format!("{operation} returned cuBLAS status {status}").into());
    }
    Ok(())
}

pub(super) struct Libraries {
    lt: Library,
    classic: Library,
}

impl Libraries {
    pub(super) fn open(lt: &Path) -> Result<Self> {
        let classic = if lt.ends_with("libcublasLt.so.12") {
            lt.with_file_name("libcublas.so.12")
        } else {
            lt.with_file_name("libcublas.so.13")
        };
        // Both libraries come from the same user-supplied CUDA distribution.
        unsafe {
            Ok(Self {
                lt: Library::new(lt)?,
                classic: Library::new(classic)?,
            })
        }
    }
}

struct Descriptor<'a> {
    handle: Handle,
    destroy: Symbol<'a, Destroy>,
}

impl<'a> Descriptor<'a> {
    fn new(lib: &'a Library, name: &str, create: impl FnOnce(*mut Handle) -> i32) -> Result<Self> {
        let mut handle = ptr::null_mut();
        // The symbol borrows the library so it cannot be unloaded before Drop.
        let destroy = unsafe { lib.get(format!("{name}Destroy").as_bytes())? };
        check(create(&mut handle), name)?;
        Ok(Self { handle, destroy })
    }

    fn set<T>(&self, set: &Symbol<'_, Set>, key: i32, value: T) -> Result<()> {
        check(
            unsafe {
                set(
                    self.handle,
                    key,
                    ptr::from_ref(&value).cast(),
                    size_of::<T>(),
                )
            },
            "cuBLASLt attribute",
        )
    }
}

impl Drop for Descriptor<'_> {
    fn drop(&mut self) {
        unsafe { (self.destroy)(self.handle) };
    }
}

pub(super) struct Blas<'a> {
    libs: &'a Libraries,
    lt: Descriptor<'a>,
    classic: Handle,
    destroy: Symbol<'a, Destroy>,
    scratch: CUdeviceptr,
}

impl Drop for Blas<'_> {
    fn drop(&mut self) {
        unsafe { (self.destroy)(self.classic) };
    }
}

#[derive(Clone, Copy)]
pub(super) struct Linear {
    pub rows: u32,
    pub inputs: u32,
    pub outputs: u32,
    pub weight: CUdeviceptr,
    pub bias: CUdeviceptr,
    pub input: CUdeviceptr,
    pub output: CUdeviceptr,
}

impl<'a> Blas<'a> {
    pub(super) fn new(libs: &'a Libraries, scratch: CUdeviceptr) -> Result<Self> {
        unsafe {
            let init = libs.lt.get::<Create>(b"cublasLtCreate")?;
            let lt = Descriptor::new(&libs.lt, "cublasLt", |p| init(p))?;
            let destroy = libs.classic.get::<Destroy>(b"cublasDestroy_v2")?;
            let create = libs.classic.get::<Create>(b"cublasCreate_v2")?;
            let mut classic = ptr::null_mut();
            check(create(&mut classic), "cublasCreate_v2")?;
            let result = Self {
                libs,
                lt,
                classic,
                destroy,
                scratch,
            };
            let mode = libs.classic.get::<SetMath>(b"cublasSetMathMode")?;
            check(mode(classic, TF32_TENSOR_OP_MATH), "cublasSetMathMode")?;
            Ok(result)
        }
    }

    fn matrix(&self, rows: u32, cols: u32) -> Result<Descriptor<'_>> {
        let lib = &self.libs.lt;
        let create = unsafe { lib.get::<Matrix>(b"cublasLtMatrixLayoutCreate")? };
        Descriptor::new(lib, "cublasLtMatrixLayout", |p| unsafe {
            create(p, CUDA_R_32F, rows.into(), cols.into(), rows.into())
        })
    }

    /// Returns true when the projection also wrote the activation.
    ///
    /// # Safety
    /// The current context must own all allocations and the stream. The
    /// matrices and the shared workspace must remain live and exclusive
    /// until all graph executions using them have finished.
    pub(super) unsafe fn affine(
        &self,
        op: Linear,
        stream: CUstream,
        projection: Option<Projection<'_>>,
    ) -> Result<bool> {
        if op.outputs == 1 {
            // The value head accumulates into the prefilled bias vector.
            unsafe {
                self.sgemm(
                    [op.weight, op.input, op.output],
                    [1, op.rows, op.inputs],
                    false,
                    1.0,
                    stream,
                )?
            };
            return Ok(false);
        }
        let lib = &self.libs.lt;
        // Y^T = W X^T + b. The stored weights are interpreted as W^T.
        let a = self.matrix(op.inputs, op.outputs)?;
        let b = self.matrix(op.inputs, op.rows)?;
        let c = self.matrix(op.outputs, op.rows)?;
        unsafe {
            let init = lib.get::<Operation>(b"cublasLtMatmulDescCreate")?;
            let desc = Descriptor::new(lib, "cublasLtMatmulDesc", |p| {
                init(p, FAST_TF32, CUDA_R_32F)
            })?;
            let set = lib.get::<Set>(b"cublasLtMatmulDescSetAttribute")?;
            desc.set(&set, TRANSPOSE_A, 1i32)?;
            desc.set(&set, EPILOGUE, EPILOGUE_BIAS)?;
            desc.set(&set, BIAS_POINTER, op.bias)?;
            let create = lib.get::<Create>(b"cublasLtMatmulPreferenceCreate")?;
            let pref = Descriptor::new(lib, "cublasLtMatmulPreference", |p| create(p))?;
            let set = lib.get::<Set>(b"cublasLtMatmulPreferenceSetAttribute")?;
            pref.set(&set, MAX_WORKSPACE_BYTES, LT_WORKSPACE as u64)?;
            let select = lib.get::<Select>(b"cublasLtMatmulAlgoGetHeuristic")?;
            let mut choice = Heuristic::default();
            let mut returned = 0;
            check(
                select(
                    self.lt.handle,
                    desc.handle,
                    a.handle,
                    b.handle,
                    c.handle,
                    c.handle,
                    pref.handle,
                    1,
                    &mut choice,
                    &mut returned,
                ),
                "cublasLtMatmulAlgoGetHeuristic",
            )?;
            if returned != 1 || choice.state != 0 || choice.workspace_bytes > LT_WORKSPACE {
                return Err("no applicable cuBLASLt algorithm within the reference budget".into());
            }
            if let Some(p) = projection
                && p.try_launch(lib, &choice.algorithm, op, stream)?
            {
                return Ok(true);
            }
            let launch = lib.get::<Matmul>(b"cublasLtMatmul")?;
            check(
                launch(
                    self.lt.handle,
                    desc.handle,
                    &1.0,
                    op.weight as Handle,
                    a.handle,
                    op.input as Handle,
                    b.handle,
                    &0.0,
                    op.output as Handle,
                    c.handle,
                    op.output as Handle,
                    c.handle,
                    &choice.algorithm,
                    self.scratch as Handle,
                    LT_WORKSPACE,
                    stream.as_raw(),
                ),
                "cublasLtMatmul",
            )?;
            Ok(false)
        }
    }

    /// Form the optional input gradient followed by the weight gradient.
    ///
    /// # Safety
    /// The lifetime and context requirements of `affine` apply. Each gradient
    /// must match its corresponding contiguous FP32 matrix. Destinations must
    /// be writable and disjoint from each other, the inputs and the workspace.
    pub(super) unsafe fn backward(
        &self,
        op: Linear,
        grad_affine: CUdeviceptr,
        grad_weight: CUdeviceptr,
        grad_input: Option<CUdeviceptr>,
        stream: CUstream,
    ) -> Result<()> {
        // Interpret the row-major buffers as transposed column-major matrices.
        // dX^T = W^T dY^T. The first layer has no trainable predecessor.
        if let Some(dx) = grad_input {
            unsafe {
                self.sgemm(
                    [op.weight, grad_affine, dx],
                    [op.inputs, op.rows, op.outputs],
                    false,
                    0.0,
                    stream,
                )?;
            }
        }
        // dW^T = X^T dY. For the value head PyTorch passes dY directly as
        // one column with leading dimension rows, matching the recorded NN call.
        unsafe {
            self.sgemm(
                [op.input, grad_affine, grad_weight],
                [op.inputs, op.outputs, op.rows],
                op.outputs != 1,
                0.0,
                stream,
            )
        }
    }

    // Column-major C = A op(B) + beta C with packed leading dimensions.
    unsafe fn sgemm(
        &self,
        [a, b, c]: [CUdeviceptr; 3],
        [m, n, k]: [u32; 3],
        transpose_b: bool,
        beta: f32,
        stream: CUstream,
    ) -> Result<()> {
        let (m, n, k) = (i32::try_from(m)?, i32::try_from(n)?, i32::try_from(k)?);
        let lib = &self.libs.classic;
        unsafe {
            let bind = lib.get::<SetStream>(b"cublasSetStream_v2")?;
            let workspace = lib.get::<SetWorkspace>(b"cublasSetWorkspace_v2")?;
            let sgemm = lib.get::<Sgemm>(b"cublasSgemm_v2")?;
            check(bind(self.classic, stream.as_raw()), "cublasSetStream_v2")?;
            check(
                workspace(self.classic, self.scratch as Handle, WORKSPACE),
                "cublasSetWorkspace_v2",
            )?;
            check(
                sgemm(
                    self.classic,
                    0,
                    i32::from(transpose_b),
                    m,
                    n,
                    k,
                    &1.0,
                    a as Handle,
                    m,
                    b as Handle,
                    if transpose_b { n } else { k },
                    &beta,
                    c as Handle,
                    m,
                ),
                "cublasSgemm_v2",
            )
        }
    }
}
