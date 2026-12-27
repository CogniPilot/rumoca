// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Serialize borrowed-stream submissions with a dependency on the GPU.

use super::{
    CUresult, CUstream, CUstreamRaw, CudaDriver, CudaError, Event, EventApi, RawEvent, cuda_check,
};
use std::ffi::c_void;

type Wait = unsafe extern "C" fn(CUstreamRaw, RawEvent, u32) -> CUresult;

/// A series of submissions sharing a workspace across runtime streams.
/// The event, not the lifetime of any previous stream, orders reuse.
pub struct CudaSequence<'d> {
    driver: &'d CudaDriver,
    api: EventApi,
    event: Option<Event>,
    wait: Wait,
}

impl CudaDriver {
    /// Create a fence in the currently borrowed CUDA context.
    pub fn external_sequence(&self) -> Result<CudaSequence<'_>, CudaError> {
        let api = EventApi::load(self)?;
        // SAFETY: the library is retained by the driver through drop.
        let wait = *unsafe { self._lib.get::<Wait>(b"cuStreamWaitEvent\0") }
            .map_err(|e| CudaError::MissingSymbol(e.to_string()))?;
        let event = Some(self.in_context(|| api.event())?);
        Ok(CudaSequence {
            driver: self,
            api,
            event,
            wait,
        })
    }
}

struct Pending<'d>(&'d CudaDriver, CUstream);

impl Drop for Pending<'_> {
    fn drop(&mut self) {
        let _ = self.0.stream_synchronize(self.1);
    }
}

impl CudaSequence<'_> {
    /// Enqueue work on a runtime stream that may change at each invocation.
    /// After the first record, the next wait uses the last recorded event.
    ///
    /// # Safety
    /// The stream must be live until this method returns. All work must be
    /// submitted to that stream, with resources retained until completion.
    /// Only use inside the owning driver's borrowed context.
    pub unsafe fn submit<E: From<CudaError>>(
        &mut self,
        raw: *mut c_void,
        work: impl FnOnce(CUstream) -> Result<(), E>,
    ) -> Result<(), E> {
        // SAFETY: the caller guarantees liveness and the driver verifies context.
        let stream = unsafe { self.driver.external_stream(raw) }?;
        let event = self.event.as_ref().expect("sequence is live");
        cuda_check(
            unsafe { (self.wait)(raw, event.raw, 0) },
            "cuStreamWaitEvent",
        )?;
        let pending = Pending(self.driver, stream);
        work(stream)?;
        self.api.record(event, stream)?;
        std::mem::forget(pending);
        Ok(())
    }

    /// Wait only for work in this sequence.
    pub fn finish(&self) -> Result<(), CudaError> {
        let event = self.event.as_ref().expect("sequence is live");
        cuda_check(
            unsafe { (self.api.synchronize)(event.raw) },
            "cuEventSynchronize",
        )
    }
}

impl Drop for CudaSequence<'_> {
    fn drop(&mut self) {
        let _ = self.driver.in_context::<_, CudaError>(|| {
            let result = self.finish();
            self.event.take();
            result
        });
    }
}
