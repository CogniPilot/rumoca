// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Page-locked host storage for transfers using the driver's lifetime.

use super::{CUdeviceptr, CUresult, CudaDriver, CudaError, cuda_check};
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

/// Page-locked host storage reserved for kernels on this driver's context.
/// There is no host slice while the device can read or write the allocation.
pub struct MappedBytes<'a> {
    mapping: Mapping<PinnedBytes<'a>>,
}

impl MappedBytes<'_> {
    /// Use only with the allocating context. Finish enqueueing work before
    /// dropping this owner. Order overlapping accesses with stream dependencies.
    pub fn device_ptr(&self) -> CUdeviceptr {
        self.mapping.address
    }
}

impl CudaDriver {
    /// Allocate zeroed, host-backed device storage outside capture. Verify
    /// both the live device and the actual address in its current context.
    pub fn mapped_bytes(&self, bytes: NonZeroUsize) -> Result<MappedBytes<'_>, CudaError> {
        const CAN_MAP_HOST_MEMORY: i32 = 19;
        const UNIFIED_ADDRESSING: i32 = 41;
        let capabilities = self.in_context::<_, CudaError>(|| {
            Ok([
                self.device_limit(CAN_MAP_HOST_MEMORY)?,
                self.device_limit(UNIFIED_ADDRESSING)?,
            ])
        })?;
        let mapping = Mapping::new(capabilities, || self.pinned_bytes(bytes))?;
        Ok(MappedBytes { mapping })
    }

    fn mapped_address(&self, host: CUdeviceptr) -> Result<CUdeviceptr, CudaError> {
        type Attribute = unsafe extern "C" fn(*mut c_void, i32, CUdeviceptr) -> CUresult;
        const DEVICE_POINTER: i32 = 3;
        // SAFETY: the signature matches CUDA's cuPointerGetAttribute.
        let query = unsafe { self._lib.get::<Attribute>(b"cuPointerGetAttribute\0") }
            .map_err(|e| CudaError::MissingSymbol(format!("cuPointerGetAttribute: {e}")))?;
        let mut ptr = 0u64;
        // SAFETY: DEVICE_POINTER writes a CUdeviceptr. The caller owns the live allocation.
        cuda_check(
            unsafe { query((&raw mut ptr).cast(), DEVICE_POINTER, host) },
            "cuPointerGetAttribute",
        )?;
        Ok(ptr)
    }
}

trait HostAllocation {
    fn addresses(&self) -> Result<(CUdeviceptr, CUdeviceptr), CudaError>;
    fn synchronize(&self) -> Result<(), CudaError>;
}

impl HostAllocation for PinnedBytes<'_> {
    fn addresses(&self) -> Result<(CUdeviceptr, CUdeviceptr), CudaError> {
        let host = self.ptr.as_ptr().addr() as CUdeviceptr;
        let device = self
            .driver
            .in_context(|| self.driver.mapped_address(host))?;
        Ok((host, device))
    }

    fn synchronize(&self) -> Result<(), CudaError> {
        self.driver.in_context(|| self.driver.synchronize())
    }
}

struct Mapping<T: HostAllocation> {
    owner: Option<T>,
    address: CUdeviceptr,
}

impl<T: HostAllocation> Mapping<T> {
    fn new(
        capabilities: [u32; 2],
        allocate: impl FnOnce() -> Result<T, CudaError>,
    ) -> Result<Self, CudaError> {
        if capabilities.contains(&0) {
            return Err(CudaError::InvalidInput {
                operation: "mapped_bytes",
                message: "device must support host mapping and unified addressing".into(),
            });
        }
        let owner = allocate()?;
        let (host, address) = owner.addresses()?;
        if address == 0 || address != host {
            return Err(CudaError::InvalidInput {
                operation: "mapped_bytes",
                message: "expected a unified address for cuMemAllocHost".into(),
            });
        }
        Ok(Self {
            owner: Some(owner),
            address,
        })
    }
}

impl<T: HostAllocation> Drop for Mapping<T> {
    fn drop(&mut self) {
        // Include every stream, even on an early error. If synchronization
        // fails, never free a mapping that might still be in flight.
        if let Some(owner) = self.owner.take()
            && owner.synchronize().is_err()
        {
            std::mem::forget(owner);
        }
    }
}

#[cfg(test)]
mod tests;
