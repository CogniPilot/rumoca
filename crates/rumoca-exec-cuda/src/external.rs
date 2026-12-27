// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind execution to a caller-owned CUDA stream for a bounded scope.
//! Never destroy its context. Track only objects created by this driver.

use crate::{
    CUcontext, CUdevice, CUdeviceptr, CUmoduleRaw, CUresult, CUstream, CUstreamRaw, CudaDriver,
    CudaError, cuda_check,
};
use libloading::Library;
use std::{cell::RefCell, collections::BTreeSet, ffi::c_void, ptr};

type Query = unsafe extern "C" fn(CUstreamRaw, *mut CUcontext) -> CUresult;
pub(super) type Device = unsafe extern "C" fn(*mut CUdevice) -> CUresult;
type Copy = unsafe extern "C" fn(CUdeviceptr, CUdeviceptr, usize, CUstreamRaw) -> CUresult;
type Unload = unsafe extern "C" fn(CUmoduleRaw) -> CUresult;

pub(super) struct SharedContext {
    query: Query,
    copy: Copy,
    unload: Unload,
    allocations: RefCell<BTreeSet<CUdeviceptr>>,
    modules: RefCell<Vec<CUmoduleRaw>>,
}

impl SharedContext {
    pub(super) fn new(library: &Library, raw: CUstreamRaw) -> Result<(Self, CUcontext), CudaError> {
        let missing = |e: libloading::Error| CudaError::MissingSymbol(e.to_string());
        // SAFETY: function signatures match the driver ABI. The parent
        // retains this library through the final release of the resources.
        let this = unsafe {
            Self {
                query: *library.get::<Query>(b"cuStreamGetCtx\0").map_err(missing)?,
                copy: *library
                    .get::<Copy>(b"cuMemcpyDtoDAsync_v2\0")
                    .map_err(missing)?,
                unload: *library
                    .get::<Unload>(b"cuModuleUnload\0")
                    .map_err(missing)?,
                allocations: RefCell::default(),
                modules: RefCell::default(),
            }
        };
        let context = this.context(raw)?;
        Ok((this, context))
    }

    fn context(&self, stream: CUstreamRaw) -> Result<CUcontext, CudaError> {
        if stream.addr() <= 2 {
            return Err(CudaError::InvalidInput {
                operation: "cuStreamGetCtx",
                message: "expected an explicit CUDA stream".into(),
            });
        }
        let mut result = ptr::null_mut();
        cuda_check(
            unsafe { (self.query)(stream, &mut result) },
            "cuStreamGetCtx",
        )?;
        Ok(result)
    }

    pub(super) fn track(&self, ptr: CUdeviceptr) {
        self.allocations.borrow_mut().insert(ptr);
    }

    pub(super) fn forget(&self, ptr: CUdeviceptr) {
        self.allocations.borrow_mut().remove(&ptr);
    }

    pub(super) fn module(&self, handle: CUmoduleRaw) {
        self.modules.borrow_mut().push(handle);
    }
}

impl CudaDriver {
    pub(super) fn loaded_module(&self, raw: CUmoduleRaw) -> crate::CUmodule {
        if let Some(shared) = &self.shared {
            shared.module(raw);
        }
        crate::CUmodule(raw)
    }

    /// Borrow the owning context of an explicit CUDA stream. The scope
    /// releases its allocations and modules without destroying that context.
    ///
    /// # Safety
    /// The caller must keep the stream alive until entry to the closure,
    /// keep the context alive until return and finish submissions before
    /// dropping their resources. Do not pop the context inside `work`.
    pub unsafe fn with_external_context<T, E: From<CudaError>>(
        raw: *mut c_void,
        work: impl FnOnce(&Self) -> Result<T, E>,
    ) -> Result<T, E> {
        let driver = Self::open(Some(raw))?;
        driver.in_context(|| work(&driver))
    }

    /// Import another explicit stream belonging to the same context.
    ///
    /// # Safety
    /// The given native stream must be live through all uses of the result.
    pub(super) unsafe fn external_stream(&self, raw: *mut c_void) -> Result<CUstream, CudaError> {
        if self.shared()?.context(raw)? != self.ctx {
            return Err(CudaError::InvalidInput {
                operation: "cuStreamGetCtx",
                message: "different CUDA context".into(),
            });
        }
        Ok(CUstream(raw))
    }

    fn shared(&self) -> Result<&SharedContext, CudaError> {
        self.shared.as_ref().ok_or_else(|| CudaError::InvalidInput {
            operation: "external_stream",
            message: "requires a borrowed CUDA context".into(),
        })
    }

    /// Enqueue a device copy in the borrowed context.
    ///
    /// # Safety
    /// Both regions must be live, nonoverlapping, and large enough for
    /// this transfer until the stream has consumed them.
    pub unsafe fn copy_external_async(
        &self,
        dst: CUdeviceptr,
        src: CUdeviceptr,
        bytes: usize,
        stream: CUstream,
    ) -> Result<(), CudaError> {
        cuda_check(
            unsafe { (self.shared()?.copy)(dst, src, bytes, stream.0) },
            "cuMemcpyDtoDAsync",
        )
    }
}

impl SharedContext {
    pub(super) fn release(&self, driver: &CudaDriver) {
        for &ptr in self.allocations.borrow().iter() {
            unsafe { (driver.cu_mem_free)(ptr) };
        }
        for &module in self.modules.borrow().iter().rev() {
            unsafe { (self.unload)(module) };
        }
    }
}
