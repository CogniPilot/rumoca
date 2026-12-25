//! Measure a resident graph with device events on its execution stream.

use super::{CUresult, CUstream, CUstreamRaw, CudaDriver, CudaError, CudaGraph, cuda_check};
use std::{ffi::c_void, ptr, time::Duration};

type RawEvent = *mut c_void;
type Create = unsafe extern "C" fn(*mut RawEvent, u32) -> CUresult;
type Record = unsafe extern "C" fn(RawEvent, CUstreamRaw) -> CUresult;
type EventCall = unsafe extern "C" fn(RawEvent) -> CUresult;
type Elapsed = unsafe extern "C" fn(*mut f32, RawEvent, RawEvent) -> CUresult;

struct Event<'device> {
    driver: &'device CudaDriver,
    raw: RawEvent,
    destroy: EventCall,
}

impl<'device> Event<'device> {
    fn new(
        driver: &'device CudaDriver,
        create: Create,
        destroy: EventCall,
    ) -> Result<Self, CudaError> {
        let mut raw = ptr::null_mut();
        cuda_check(unsafe { create(&mut raw, 0) }, "cuEventCreate")?;
        Ok(Self {
            driver,
            raw,
            destroy,
        })
    }
}

impl Drop for Event<'_> {
    fn drop(&mut self) {
        let _ = self
            .driver
            .in_context(|| cuda_check(unsafe { (self.destroy)(self.raw) }, "cuEventDestroy"));
    }
}

/// Reusable CUDA event pair for timing completed graph launches.
pub struct CudaGraphTimer<'device> {
    start: Event<'device>,
    end: Event<'device>,
    record: Record,
    synchronize: EventCall,
    elapsed: Elapsed,
}

impl CudaDriver {
    /// Allocate one event pair in this driver's context.
    pub fn graph_timer(&self) -> Result<CudaGraphTimer<'_>, CudaError> {
        macro_rules! event_symbol {
            ($name:literal, $ty:ty) => {{
                *unsafe { self._lib.get::<$ty>(concat!($name, "\0").as_bytes()) }
                    .map_err(|error| CudaError::MissingSymbol(format!("{}: {error}", $name)))?
            }};
        }
        let create = event_symbol!("cuEventCreate", Create);
        let destroy = event_symbol!("cuEventDestroy_v2", EventCall);
        let record = event_symbol!("cuEventRecord", Record);
        let synchronize = event_symbol!("cuEventSynchronize", EventCall);
        let elapsed = event_symbol!("cuEventElapsedTime", Elapsed);
        self.in_context(|| {
            Ok(CudaGraphTimer {
                start: Event::new(self, create, destroy)?,
                end: Event::new(self, create, destroy)?,
                record,
                synchronize,
                elapsed,
            })
        })
    }
}

impl CudaGraphTimer<'_> {
    /// Launch the graph once and return elapsed device time after it finishes.
    ///
    /// # Safety
    ///
    /// The stream belongs to the graph's CUDA context. The caller coordinates
    /// accesses to resident buffers and keeps them alive until completion.
    pub unsafe fn measure(
        &mut self,
        graph: &CudaGraph<'_>,
        stream: CUstream,
    ) -> Result<Duration, CudaError> {
        if !ptr::eq(self.start.driver, graph.driver) {
            return Err(CudaError::InvalidInput {
                operation: "measure_graph",
                message: "the graph and timer must use the same CUDA context".into(),
            });
        }
        graph.driver.in_context(|| {
            cuda_check(
                unsafe { (self.record)(self.start.raw, stream.0) },
                "cuEventRecord",
            )?;
            cuda_check(
                unsafe { (graph.launch)(graph.executable, stream.0) },
                "cuGraphLaunch",
            )?;
            cuda_check(
                unsafe { (self.record)(self.end.raw, stream.0) },
                "cuEventRecord",
            )?;
            cuda_check(
                unsafe { (self.synchronize)(self.end.raw) },
                "cuEventSynchronize",
            )?;
            let mut millis = 0.0;
            cuda_check(
                unsafe { (self.elapsed)(&mut millis, self.start.raw, self.end.raw) },
                "cuEventElapsedTime",
            )?;
            Duration::try_from_secs_f64(f64::from(millis) / 1_000.0).map_err(|error| {
                CudaError::InvalidInput {
                    operation: "cuEventElapsedTime",
                    message: error.to_string(),
                }
            })
        })
    }
}
