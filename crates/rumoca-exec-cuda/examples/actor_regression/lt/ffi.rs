// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Minimal cuBLASLt 12/13 C ABI. Loaded from the operator-supplied
//! library at run time. No SDK or NVIDIA source is shipped here.
//! <https://docs.nvidia.com/cuda/cublas/index.html#using-the-cublaslt-api>

use super::{Destroy, Handle, Init, Result, check};
use libloading::Library;
use std::{ffi::c_void, marker::PhantomData, path::Path, ptr};

#[derive(Clone, Copy, Default)]
#[repr(C)]
pub(crate) struct Algorithm([u64; 8]);

#[derive(Clone, Copy, Default)]
#[repr(C)]
pub(super) struct Candidate {
    pub algo: Algorithm,
    pub workspace: usize,
    pub status: i32,
    pub waves: f32,
    reserved: [i32; 4],
}

const _: () = assert!(size_of::<Candidate>() == 96);

type Operation = unsafe extern "C" fn(*mut Handle, i32, i32) -> i32;
type Layout = unsafe extern "C" fn(*mut Handle, i32, u64, u64, i64) -> i32;
type Set = unsafe extern "C" fn(Handle, i32, *const c_void, usize) -> i32;
type Get = unsafe extern "C" fn(*const Algorithm, i32, *mut c_void, usize, *mut usize) -> i32;
type Query = unsafe extern "C" fn(
    Handle,
    Handle,
    Handle,
    Handle,
    Handle,
    Handle,
    Handle,
    i32,
    *mut Candidate,
    *mut i32,
) -> i32;
type Validate = unsafe extern "C" fn(
    Handle,
    Handle,
    Handle,
    Handle,
    Handle,
    Handle,
    *const Algorithm,
    *mut Candidate,
) -> i32;
type Multiply = unsafe extern "C" fn(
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
    *const Algorithm,
    Handle,
    usize,
    Handle,
) -> i32;

pub(crate) struct Api {
    pub(super) handle: Handle,
    destroy: Destroy,
    operation: Operation,
    operation_destroy: Destroy,
    operation_set: Set,
    layout: Layout,
    layout_destroy: Destroy,
    preference: Init,
    preference_destroy: Destroy,
    preference_set: Set,
    pub(super) query: Query,
    pub(super) validate: Validate,
    pub(super) multiply: Multiply,
    config: Get,
    capability: Get,
    pub version: usize,
    _library: Library,
}

impl Drop for Api {
    fn drop(&mut self) {
        // SAFETY: the owning handle is unique and the library is still loaded.
        if !self.handle.is_null() {
            unsafe { (self.destroy)(self.handle) };
        }
    }
}

pub(super) struct Owned<'a> {
    pub raw: Handle,
    destroy: Destroy,
    _api: PhantomData<&'a Api>,
}

impl Drop for Owned<'_> {
    fn drop(&mut self) {
        // SAFETY: construction pairs each descriptor with its own destructor.
        unsafe { (self.destroy)(self.raw) };
    }
}

impl Api {
    pub(crate) fn supported(version: usize) -> bool {
        (120000..140000).contains(&version)
    }

    pub(crate) fn open(path: &Path) -> Result<Self> {
        // SAFETY: the supplied path names the trusted cuBLASLt library or cuBLAS linked to it.
        // Resolve the complete interface before creating the owning handle.
        unsafe {
            let lib = Library::new(path)?;
            let version = lib.get::<unsafe extern "C" fn() -> usize>(b"cublasLtGetVersion")?();
            if !Self::supported(version) {
                return Err(format!("unsupported cuBLASLt version {version}").into());
            }
            let init = *lib.get::<Init>(b"cublasLtCreate")?;
            let mut api = Self {
                handle: ptr::null_mut(),
                destroy: *lib.get(b"cublasLtDestroy")?,
                operation: *lib.get(b"cublasLtMatmulDescCreate")?,
                operation_destroy: *lib.get(b"cublasLtMatmulDescDestroy")?,
                operation_set: *lib.get(b"cublasLtMatmulDescSetAttribute")?,
                layout: *lib.get(b"cublasLtMatrixLayoutCreate")?,
                layout_destroy: *lib.get(b"cublasLtMatrixLayoutDestroy")?,
                preference: *lib.get(b"cublasLtMatmulPreferenceCreate")?,
                preference_destroy: *lib.get(b"cublasLtMatmulPreferenceDestroy")?,
                preference_set: *lib.get(b"cublasLtMatmulPreferenceSetAttribute")?,
                query: *lib.get(b"cublasLtMatmulAlgoGetHeuristic")?,
                validate: *lib.get(b"cublasLtMatmulAlgoCheck")?,
                multiply: *lib.get(b"cublasLtMatmul")?,
                config: *lib.get(b"cublasLtMatmulAlgoConfigGetAttribute")?,
                capability: *lib.get(b"cublasLtMatmulAlgoCapGetAttribute")?,
                version,
                _library: lib,
            };
            check(init(&mut api.handle), "Lt create")?;
            Ok(api)
        }
    }

    fn new_descriptor(
        &self,
        destroy: Destroy,
        create: impl FnOnce(*mut Handle) -> i32,
    ) -> Result<Owned<'_>> {
        let mut raw = ptr::null_mut();
        check(create(&mut raw), "Lt descriptor")?;
        Ok(Owned {
            raw,
            destroy,
            _api: PhantomData,
        })
    }

    /// Each packed row-major operand is a column-major view of its transpose.
    pub(super) fn layout(&self, rows: u32, cols: u32) -> Result<Owned<'_>> {
        self.new_descriptor(self.layout_destroy, |handle| {
            // SAFETY: the geometry check ensures positive packed dimensions.
            unsafe { (self.layout)(handle, super::BF16, cols.into(), rows.into(), cols.into()) }
        })
    }

    pub(super) fn operation(&self, trans_a: bool, trans_b: bool) -> Result<Owned<'_>> {
        // SAFETY: create a 32F compute descriptor with FP32 alpha and beta.
        let result = self.new_descriptor(self.operation_destroy, |handle| unsafe {
            (self.operation)(handle, super::COMPUTE_32F, 0)
        })?;
        set(self.operation_set, &result, 3, i32::from(trans_a))?;
        set(self.operation_set, &result, 4, i32::from(trans_b))?;
        Ok(result)
    }

    pub(super) fn preference(&self, align: [u32; 4], workspace: usize) -> Result<Owned<'_>> {
        // SAFETY: the API receives an out-pointer to a fresh preference handle.
        let result = self.new_descriptor(self.preference_destroy, |handle| unsafe {
            (self.preference)(handle)
        })?;
        set(self.preference_set, &result, 1, workspace as u64)?;
        // Admit only full-precision reductions. Split eligibility is checked
        // again on the specific algorithm before graph construction.
        set(self.preference_set, &result, 3, 2u32)?;
        for (field, value) in (5..=8).zip(align) {
            set(self.preference_set, &result, field, value)?;
        }
        Ok(result)
    }

    pub(super) fn config(&self, algo: &Algorithm, field: i32) -> Result<u32> {
        // Inner shape and cluster shape are 16-bit IDs. The preceding
        // seven enum attributes each occupy one 32-bit word.
        match field {
            0..=6 => get(self.config, algo, field),
            7 | 8 => get::<u16>(self.config, algo, field).map(u32::from),
            _ => Err("unknown cuBLASLt algorithm attribute".into()),
        }
    }

    pub(super) fn capabilities(&self, algo: &Algorithm) -> Result<(u64, [u32; 4])> {
        let mut alignment = [0; 4];
        for (key, a) in (16..=19).zip(&mut alignment) {
            *a = get(self.capability, algo, key)?;
        }
        Ok((get(self.capability, algo, 15)?, alignment))
    }
}

fn set<T>(setter: Set, descriptor: &Owned<'_>, field: i32, value: T) -> Result<()> {
    // SAFETY: only fixed-size integer ABI attributes are passed here.
    check(
        unsafe {
            setter(
                descriptor.raw,
                field,
                ptr::from_ref(&value).cast(),
                size_of::<T>(),
            )
        },
        "Lt set attribute",
    )
}

fn get<T: Default>(getter: Get, algo: &Algorithm, field: i32) -> Result<T> {
    let mut result = T::default();
    let mut written = 0;
    // SAFETY: algorithms are returned by this library, and the output
    // pointer and capacity refer to the same integer object.
    check(
        unsafe {
            getter(
                algo,
                field,
                ptr::from_mut(&mut result).cast(),
                size_of::<T>(),
                &mut written,
            )
        },
        "Lt read attribute",
    )?;
    if written != size_of::<T>() {
        return Err("incorrect cuBLASLt attribute size".into());
    }
    Ok(result)
}
