// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Page-locked host storage for transfers using the driver's lifetime.

use super::{CUresult, CudaDriver, CudaError, cuda_check};
use std::{ffi::c_void, num::NonZeroUsize, ptr::NonNull, slice};

type Allocate = unsafe extern "C" fn(*mut *mut c_void, usize) -> CUresult;
type Release = unsafe extern "C" fn(*mut c_void) -> CUresult;

/// A zero-initialized, page-locked host buffer. Dropping it releases the allocation.
pub struct PinnedBytes<'a> {
    driver: &'a CudaDriver,
    ptr: NonNull<u8>,
    bytes: NonZeroUsize,
    release: Release,
}

impl CudaDriver {
    /// Allocate reusable host staging space. Allocation is outside copy timing.
    pub fn pinned_bytes(&self, bytes: NonZeroUsize) -> Result<PinnedBytes<'_>, CudaError> {
        if bytes.get() > isize::MAX as usize {
            return Err(CudaError::InvalidInput {
                operation: "pinned_bytes",
                message: "allocation would exceed the host slice limit".into(),
            });
        }
        // SAFETY: signatures use the size_t version of cuMemAllocHost and its matching free.
        // The borrowed driver keeps the two function pointers valid.
        let (alloc, release) = unsafe {
            let alloc = self
                ._lib
                .get::<Allocate>(b"cuMemAllocHost_v2\0")
                .map_err(|e| CudaError::MissingSymbol(format!("cuMemAllocHost_v2: {e}")))?;
            let release = self
                ._lib
                .get::<Release>(b"cuMemFreeHost\0")
                .map_err(|e| CudaError::MissingSymbol(format!("cuMemFreeHost: {e}")))?;
            (*alloc, *release)
        };
        self.in_context(|| {
            let mut raw = std::ptr::null_mut();
            // SAFETY: the driver writes a new allocation into a live pointer slot.
            cuda_check(unsafe { alloc(&mut raw, bytes.get()) }, "cuMemAllocHost")?;
            let ptr = NonNull::new(raw.cast::<u8>()).ok_or_else(|| CudaError::InvalidInput {
                operation: "cuMemAllocHost",
                message: "unexpected null allocation".into(),
            })?;
            // SAFETY: the allocation uniquely owns this many writable bytes.
            unsafe {
                ptr.as_ptr().write_bytes(0, bytes.get());
            }
            Ok(PinnedBytes {
                driver: self,
                ptr,
                bytes,
                release,
            })
        })
    }
}

impl AsMut<[u8]> for PinnedBytes<'_> {
    fn as_mut(&mut self) -> &mut [u8] {
        // SAFETY: allocation is initialized and uniquely borrowed through self.
        unsafe { slice::from_raw_parts_mut(self.ptr.as_ptr(), self.bytes.get()) }
    }
}

impl Drop for PinnedBytes<'_> {
    fn drop(&mut self) {
        let _ = self.driver.in_context::<_, CudaError>(|| {
            // SAFETY: only this instance owns the live pointer from cuMemAllocHost.
            cuda_check(
                unsafe { (self.release)(self.ptr.as_ptr().cast()) },
                "cuMemFreeHost",
            )
        });
    }
}
