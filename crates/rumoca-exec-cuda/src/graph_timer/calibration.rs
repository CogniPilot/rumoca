// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Record submission costs on a single, untimed replay.

use super::{CUstream, CudaDriver, CudaError, Event, EventApi};
use std::time::{Duration, Instant};

/// One graph submission on the default stream, in replay order.
#[derive(Clone, Copy, Debug)]
pub struct CudaSubmissionCost {
    /// Executable identity within this driver while the graph is alive.
    pub graph: usize,
    /// Host time spent submitting the launch, excluding event recording.
    pub submit: Duration,
    /// Device time between the two events bracketing this launch.
    pub device: Duration,
}

fn invalid(message: &str) -> CudaError {
    CudaError::InvalidInput {
        operation: "calibrate_submissions",
        message: message.into(),
    }
}

pub(crate) struct Calibration {
    api: EventApi,
    events: Vec<[Event; 2]>,
    costs: Vec<CudaSubmissionCost>,
}

impl Calibration {
    fn allocate(&mut self) -> Result<(), CudaError> {
        // Keep event creation outside the replay for typical schedules. For
        // longer replays grow in batches before the next event pair starts.
        const BATCH: usize = 256;
        self.events.reserve(BATCH);
        self.costs.reserve(BATCH);
        for _ in 0..BATCH {
            self.events.push([self.api.event()?, self.api.event()?]);
        }
        Ok(())
    }

    pub(crate) fn record(
        &mut self,
        graph: usize,
        stream: CUstream,
        launch: impl FnOnce() -> Result<(), CudaError>,
    ) -> Result<(), CudaError> {
        if !stream.as_raw().is_null() {
            return Err(invalid("expected a graph launch on the default stream"));
        }
        if self.costs.len() == self.events.len() {
            self.allocate()?;
        }
        let [start, end] = &self.events[self.costs.len()];
        self.api.record(start, stream)?;
        let before = Instant::now();
        launch()?;
        let submit = before.elapsed();
        self.api.record(end, stream)?;
        self.costs.push(CudaSubmissionCost {
            graph,
            submit,
            device: Duration::ZERO,
        });
        Ok(())
    }

    fn resolve(mut self) -> Result<Vec<CudaSubmissionCost>, CudaError> {
        for (cost, [start, end]) in self.costs.iter_mut().zip(&self.events) {
            cost.device = self.api.elapsed(start, end)?;
        }
        Ok(self.costs)
    }
}

// This guard is always nested inside the driver's current-context guard.
// Release all events and clear the hook even if the replay unwinds.
struct Active<'a>(&'a CudaDriver);

impl Drop for Active<'_> {
    fn drop(&mut self) {
        self.0.calibration.take();
    }
}

impl CudaDriver {
    /// Record default-stream graph enqueues during one opt-in warmup.
    ///
    /// The callback runs once. Event timing is resolved after a single final
    /// stream synchronization. Graphs should remain live throughout the replay
    /// so that the executable identities cannot be recycled.
    pub fn calibrate_submissions<E: From<CudaError>>(
        &self,
        run: impl FnOnce() -> Result<(), E>,
    ) -> Result<Vec<CudaSubmissionCost>, E> {
        if self.calibration.borrow().is_some() {
            return Err(invalid("nested calibration is not supported").into());
        }
        self.in_context(|| {
            let mut capture = Calibration {
                api: EventApi::load(self)?,
                events: Vec::new(),
                costs: Vec::new(),
            };
            capture.allocate()?;
            self.calibration.replace(Some(capture));
            let _active = Active(self);
            let result = run();
            let completed = self.stream_synchronize(CUstream::null());
            result?;
            completed?;
            let capture = self
                .calibration
                .take()
                .ok_or_else(|| invalid("missing calibration"))?;
            Ok(capture.resolve()?)
        })
    }
}
