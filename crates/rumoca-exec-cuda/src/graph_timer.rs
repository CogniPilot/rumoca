//! Measure resident graphs with device events on their execution stream.

mod calibration;
mod sequence;
pub(super) use calibration::Calibration;
pub use calibration::CudaSubmissionCost;
pub use sequence::CudaSequence;

use super::{CUresult, CUstream, CUstreamRaw, CudaDriver, CudaError, CudaGraph, cuda_check};
use std::{ffi::c_void, ptr, time::Duration};

type RawEvent = *mut c_void;
type Create = unsafe extern "C" fn(*mut RawEvent, u32) -> CUresult;
type Record = unsafe extern "C" fn(RawEvent, CUstreamRaw) -> CUresult;
type EventCall = unsafe extern "C" fn(RawEvent) -> CUresult;
type Elapsed = unsafe extern "C" fn(*mut f32, RawEvent, RawEvent) -> CUresult;

struct EventApi {
    create: Create,
    destroy: EventCall,
    record: Record,
    synchronize: EventCall,
    elapsed: Elapsed,
}

impl EventApi {
    fn load(driver: &CudaDriver) -> Result<Self, CudaError> {
        macro_rules! event_symbol {
            ($name:literal, $ty:ty) => {{
                *unsafe { driver._lib.get::<$ty>(concat!($name, "\0").as_bytes()) }
                    .map_err(|error| CudaError::MissingSymbol(format!("{}: {error}", $name)))?
            }};
        }
        Ok(Self {
            create: event_symbol!("cuEventCreate", Create),
            destroy: event_symbol!("cuEventDestroy_v2", EventCall),
            record: event_symbol!("cuEventRecord", Record),
            synchronize: event_symbol!("cuEventSynchronize", EventCall),
            elapsed: event_symbol!("cuEventElapsedTime", Elapsed),
        })
    }

    fn event(&self) -> Result<Event, CudaError> {
        let mut raw = ptr::null_mut();
        cuda_check(unsafe { (self.create)(&mut raw, 0) }, "cuEventCreate")?;
        Ok(Event {
            raw,
            destroy: self.destroy,
        })
    }

    fn record(&self, event: &Event, stream: CUstream) -> Result<(), CudaError> {
        cuda_check(
            unsafe { (self.record)(event.raw, stream.0) },
            "cuEventRecord",
        )
    }

    fn elapsed(&self, start: &Event, end: &Event) -> Result<Duration, CudaError> {
        let mut millis = 0.0;
        cuda_check(
            unsafe { (self.elapsed)(&mut millis, start.raw, end.raw) },
            "cuEventElapsedTime",
        )?;
        Duration::try_from_secs_f64(f64::from(millis) / 1_000.0).map_err(|error| {
            CudaError::InvalidInput {
                operation: "cuEventElapsedTime",
                message: error.to_string(),
            }
        })
    }
}

// Created and dropped while the owning driver context is current.
struct Event {
    raw: RawEvent,
    destroy: EventCall,
}

impl Drop for Event {
    fn drop(&mut self) {
        unsafe { (self.destroy)(self.raw) };
    }
}

/// Reusable CUDA event pair for timing completed graph launches.
pub struct CudaGraphTimer<'device> {
    driver: &'device CudaDriver,
    api: EventApi,
    events: Vec<Event>,
}

impl CudaDriver {
    /// Allocate one event pair in this driver's context.
    pub fn graph_timer(&self) -> Result<CudaGraphTimer<'_>, CudaError> {
        let api = EventApi::load(self)?;
        self.in_context(|| {
            Ok(CudaGraphTimer {
                driver: self,
                events: vec![api.event()?, api.event()?],
                api,
            })
        })
    }
}

impl Drop for CudaGraphTimer<'_> {
    fn drop(&mut self) {
        let _ = self.driver.in_context::<_, CudaError>(|| {
            self.events.clear();
            Ok(())
        });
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
        if !ptr::eq(self.driver, graph.driver) {
            return Err(CudaError::InvalidInput {
                operation: "measure_graph",
                message: "the graph and timer must use the same CUDA context".into(),
            });
        }
        self.driver.in_context(|| {
            let (start, end) = (&self.events[0], &self.events[1]);
            self.api.record(start, stream)?;
            unsafe { graph.launch_in_context(stream)? };
            self.api.record(end, stream)?;
            cuda_check(
                unsafe { (self.api.synchronize)(end.raw) },
                "cuEventSynchronize",
            )?;
            self.api.elapsed(start, end)
        })
    }
}
