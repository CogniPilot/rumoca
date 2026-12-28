//! The checked host-facing session vocabulary: experiment options, the soft
//! output cursor, and what one `advance_to` stopped on.
//!
//! Split out of [`super`] so the master algorithm stays readable inside the
//! SPEC_0021 file limits. Every aggregate here has private fields and a checked
//! constructor, so an unproven host option can never enter the session

use super::MeSessionError;
use crate::fmi_me::root::RootLocationTolerance;

/// The plain host request a checked [`MeSessionOptions`] is built from.
///
/// Public fields make the request ordinary data; the aggregate below is the
/// only thing the master algorithm ever reads, and it exists only after every
/// value has been proven.
#[derive(Debug, Clone)]
pub struct MeSessionOptionsInput {
    pub start_time: f64,
    /// The defined experiment end, or `None` for an open live session.
    pub stop_time: Option<f64>,
    pub relative_tolerance: f64,
    pub absolute_tolerance: f64,
    /// Requested trace output cadence. It is *not* the root-search resolution.
    pub output_interval: f64,
    /// The width bound on one adjacent sampled interval inside an accepted
    /// step. SPEC_0044 §6 makes this a distinct session option so trace
    /// density cannot change event semantics.
    pub root_scan_resolution: f64,
    /// The bracket width a located root must be refined to.
    pub root_location_tolerance: f64,
    pub max_wall_seconds: Option<f64>,
    /// Whether the session retains trace evidence. A live session that never
    /// publishes a `SimResult` retains none.
    pub records_trace: bool,
}

/// Checked host options the session derives its policies from.
#[derive(Debug, Clone)]
pub struct MeSessionOptions {
    start_time: f64,
    stop_time: Option<f64>,
    relative_tolerance: f64,
    absolute_tolerance: f64,
    output_interval: f64,
    root_scan_resolution: f64,
    pub(super) root_location: RootLocationTolerance,
    max_wall_seconds: Option<f64>,
    records_trace: bool,
    output_variables: Option<Vec<String>>,
    termination_owner: TerminationOwner,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum TerminationOwner {
    Session,
    Importer,
}

impl MeSessionOptions {
    /// An importing master must be able to read the last communication
    /// point before it explicitly calls Terminate or Reset.
    pub(in crate::fmi_me) fn for_importer(
        input: MeSessionOptionsInput,
    ) -> Result<Self, MeSessionError> {
        let mut options = Self::new(input)?;
        options.termination_owner = TerminationOwner::Importer;
        Ok(options)
    }

    pub(super) fn terminates_at_stop(&self) -> bool {
        self.termination_owner == TerminationOwner::Session
    }

    /// Prove every host option before a session can exist.
    pub fn new(input: MeSessionOptionsInput) -> Result<Self, MeSessionError> {
        let reject = |reason: String| MeSessionError::Options { reason };
        if !input.start_time.is_finite() {
            return Err(reject(format!(
                "the experiment start {} must be finite",
                input.start_time
            )));
        }
        if let Some(stop) = input.stop_time
            && (!stop.is_finite() || stop < input.start_time)
        {
            return Err(reject(format!(
                "the defined experiment end {stop} must be finite and must not precede the \
                 start {}",
                input.start_time
            )));
        }
        for (label, value) in [
            ("relative tolerance", input.relative_tolerance),
            ("absolute tolerance", input.absolute_tolerance),
            ("output interval", input.output_interval),
            ("root scan resolution", input.root_scan_resolution),
            ("root location tolerance", input.root_location_tolerance),
        ] {
            if !value.is_finite() || value <= 0.0 {
                return Err(reject(format!(
                    "the session {label} must be finite and positive, got {value}"
                )));
            }
        }
        if input.root_location_tolerance > input.root_scan_resolution {
            return Err(reject(format!(
                "the root location tolerance {} must not exceed the scan resolution {}",
                input.root_location_tolerance, input.root_scan_resolution
            )));
        }
        if let Some(seconds) = input.max_wall_seconds
            && (!seconds.is_finite() || seconds <= 0.0)
        {
            return Err(reject(format!(
                "the wall-clock budget {seconds} must be finite and positive"
            )));
        }
        Ok(Self {
            termination_owner: TerminationOwner::Session,
            start_time: input.start_time,
            stop_time: input.stop_time,
            relative_tolerance: input.relative_tolerance,
            absolute_tolerance: input.absolute_tolerance,
            output_interval: input.output_interval,
            root_scan_resolution: input.root_scan_resolution,
            root_location: RootLocationTolerance::Explicit(input.root_location_tolerance),
            max_wall_seconds: input.max_wall_seconds,
            records_trace: input.records_trace,
            output_variables: None,
        })
    }

    #[must_use]
    pub fn start_time(&self) -> f64 {
        self.start_time
    }

    #[must_use]
    pub fn stop_time(&self) -> Option<f64> {
        self.stop_time
    }

    #[must_use]
    pub fn relative_tolerance(&self) -> f64 {
        self.relative_tolerance
    }

    #[must_use]
    pub fn absolute_tolerance(&self) -> f64 {
        self.absolute_tolerance
    }

    #[must_use]
    pub fn output_interval(&self) -> f64 {
        self.output_interval
    }

    /// The width bound on one adjacent sampled interval inside an accepted
    /// step. Deliberately independent of [`Self::output_interval`].
    #[must_use]
    pub fn root_scan_resolution(&self) -> f64 {
        self.root_scan_resolution
    }

    /// The requested window or the driver's upper bound on interval roundoff.
    #[must_use]
    pub fn root_location_tolerance(&self) -> f64 {
        self.root_location.maximum()
    }

    pub(in crate::fmi_me) fn with_interval_roundoff(mut self) -> Self {
        self.root_location = RootLocationTolerance::IntervalRoundoff {
            ceiling: self.root_location_tolerance(),
        };
        self
    }

    #[must_use]
    pub fn max_wall_seconds(&self) -> Option<f64> {
        self.max_wall_seconds
    }

    #[must_use]
    pub fn records_trace(&self) -> bool {
        self.records_trace
    }

    /// Exact public output columns to record, in requested order.
    #[must_use]
    pub fn output_variables(&self) -> Option<&[String]> {
        self.output_variables.as_deref()
    }

    #[must_use]
    pub fn with_output_variables(mut self, output_variables: Option<Vec<String>>) -> Self {
        self.output_variables = output_variables;
        self
    }

    /// Re-anchor a defined experiment at a new start, re-proving the ordering.
    pub(super) fn restarted_at(&self, start_time: f64) -> Result<Self, MeSessionError> {
        Self::new(MeSessionOptionsInput {
            start_time,
            stop_time: self.stop_time,
            relative_tolerance: self.relative_tolerance,
            absolute_tolerance: self.absolute_tolerance,
            output_interval: self.output_interval,
            root_scan_resolution: self.root_scan_resolution,
            root_location_tolerance: self.root_location_tolerance(),
            max_wall_seconds: self.max_wall_seconds,
            records_trace: self.records_trace,
        })
        .map(|mut options| {
            options.root_location = self.root_location;
            options.with_output_variables(self.output_variables.clone())
        })
    }
}

/// What a [`super::MeSimulationSession::advance_to`] call stopped on.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MeAdvanceOutcome {
    /// The requested yield boundary was reached exactly.
    Yielded,
    /// The defined experiment end was reached.
    ReachedStop,
    /// The component terminated the simulation.
    Terminated,
}

/// The soft output schedule a batch call hands to the same incremental
/// session. It is a cursor, not a second loop: SPEC_0044 §6 ME-HOST-002.
#[derive(Debug, Clone)]
pub struct MeOutputCursor {
    times: Vec<f64>,
    next: usize,
}

impl MeOutputCursor {
    /// Build the cursor, proving the schedule is a finite strictly increasing
    /// coordinate sequence.
    pub fn new(times: Vec<f64>) -> Result<Self, MeSessionError> {
        for (index, time) in times.iter().copied().enumerate() {
            if !time.is_finite() {
                return Err(MeSessionError::Options {
                    reason: format!("output coordinate {index} is {time}, which is not finite"),
                });
            }
            if index > 0 && time <= times[index - 1] {
                return Err(MeSessionError::Options {
                    reason: format!(
                        "output coordinates must be sorted and unique; {time} follows {}",
                        times[index - 1]
                    ),
                });
            }
        }
        Ok(Self { times, next: 0 })
    }

    #[must_use]
    pub fn empty() -> Self {
        Self {
            times: Vec::new(),
            next: 0,
        }
    }

    #[must_use]
    pub fn peek(&self) -> Option<f64> {
        self.times.get(self.next).copied()
    }

    pub(super) fn advance(&mut self) {
        self.next = self.next.saturating_add(1);
    }

    /// Restart the schedule, so a reset session replays the same soft
    /// observation coordinates it was built with.
    pub fn rewind(&mut self) {
        self.next = 0;
    }

    #[must_use]
    pub fn remaining(&self) -> usize {
        self.times.len().saturating_sub(self.next)
    }
}

pub(super) fn trace_capacity(options: &MeSessionOptions) -> usize {
    if !options.records_trace() {
        return 0;
    }
    let Some(stop) = options.stop_time() else {
        return 0;
    };
    let width = (stop - options.start_time()).abs();
    let interval = options.output_interval();
    let estimate = (width / interval).ceil();
    if !estimate.is_finite() || estimate < 0.0 {
        return 0;
    }
    // SPEC_0021: Exception - conversion bounds are established by the adjacent invariant.
    #[allow(clippy::cast_possible_truncation, clippy::cast_sign_loss)]
    (estimate as usize).saturating_add(1).min(1 << 22)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::fmi_me::driver::batch_session_options;
    use rumoca_ir_solve::fmi::RootLocationPlan;

    fn input(stop_time: Option<f64>, records_trace: bool) -> MeSessionOptionsInput {
        MeSessionOptionsInput {
            start_time: 0.0,
            stop_time,
            relative_tolerance: 1.0e-6,
            absolute_tolerance: 1.0e-6,
            output_interval: 0.1,
            root_scan_resolution: 0.1,
            root_location_tolerance: 1.0e-9,
            max_wall_seconds: None,
            records_trace,
        }
    }

    fn options(stop_time: Option<f64>, records_trace: bool) -> MeSessionOptions {
        MeSessionOptions::new(input(stop_time, records_trace)).expect("fixture options are checked")
    }

    #[test]
    fn the_output_cursor_is_a_cursor_rather_than_a_loop() {
        let mut cursor = MeOutputCursor::new(vec![0.0, 0.5, 1.0]).expect("sorted unique");
        assert_eq!(cursor.remaining(), 3);
        assert_eq!(cursor.peek(), Some(0.0));
        cursor.advance();
        assert_eq!(cursor.peek(), Some(0.5));
        cursor.advance();
        cursor.advance();
        assert_eq!(cursor.peek(), None);
        assert_eq!(cursor.remaining(), 0);
        cursor.advance();
        assert_eq!(cursor.remaining(), 0);
        cursor.rewind();
        assert_eq!(cursor.peek(), Some(0.0));
    }

    #[test]
    fn an_unsorted_or_non_finite_output_schedule_is_rejected() {
        assert!(MeOutputCursor::new(vec![0.0, 1.0, 0.5]).is_err());
        assert!(MeOutputCursor::new(vec![0.0, 0.0]).is_err());
        assert!(MeOutputCursor::new(vec![f64::NAN]).is_err());
        assert!(MeOutputCursor::new(Vec::new()).is_ok());
    }

    #[test]
    fn host_options_prove_ordering_positivity_and_a_legal_budget() {
        let mut backward = input(Some(1.0), true);
        backward.stop_time = Some(-1.0);
        assert!(MeSessionOptions::new(backward).is_err());

        let mut zero_interval = input(Some(1.0), true);
        zero_interval.output_interval = 0.0;
        assert!(MeSessionOptions::new(zero_interval).is_err());

        let mut coarse_location = input(Some(1.0), true);
        coarse_location.root_location_tolerance = 1.0;
        assert!(MeSessionOptions::new(coarse_location).is_err());

        let mut bad_budget = input(Some(1.0), true);
        bad_budget.max_wall_seconds = Some(0.0);
        assert!(MeSessionOptions::new(bad_budget).is_err());

        let mut infinite_start = input(Some(1.0), true);
        infinite_start.start_time = f64::INFINITY;
        assert!(MeSessionOptions::new(infinite_start).is_err());
    }

    #[test]
    fn an_initialization_only_experiment_has_equal_finite_bounds() {
        let checked = MeSessionOptions::new(input(Some(0.0), true))
            .expect("equal bounds request one settled initialization observation");
        assert_eq!(
            checked.start_time(),
            checked.stop_time().expect("defined stop")
        );
        assert_eq!(trace_capacity(&checked), 1);
    }

    #[test]
    fn the_root_scan_resolution_is_independent_of_the_output_cadence() {
        let mut fine_scan = input(Some(1.0), true);
        fine_scan.output_interval = 0.5;
        fine_scan.root_scan_resolution = 1.0e-3;
        let checked = MeSessionOptions::new(fine_scan).expect("independent options are legal");
        assert!((checked.output_interval() - 0.5).abs() <= f64::EPSILON);
        assert!((checked.root_scan_resolution - 1.0e-3).abs() <= f64::EPSILON);
    }

    #[test]
    fn automatic_location_uses_the_sampled_step_and_preserves_the_scan_ceiling() {
        let plan = RootLocationPlan::STANDARD;
        let batch = batch_session_options(&plan, 0.0, 14.0, 1e-6, 1e-6, 0.003, None)
            .expect("valid batch experiment");
        let step = 1.0e-8;
        let local = batch.root_location.for_interval(&plan, 0.0, step);
        assert!(local < batch.root_location_tolerance());
        assert_eq!(local.to_bits(), plan.interval_roundoff(0.0, step).to_bits());
        let resumed = batch.restarted_at(0.5).expect("valid restart");
        assert_eq!(resumed.root_location, batch.root_location);
        assert_eq!(
            resumed
                .root_location
                .for_interval(&plan, 0.5, 0.5 + step)
                .to_bits(),
            batch.root_location_tolerance().to_bits()
        );
    }

    #[test]
    fn an_explicit_window_is_preserved_for_short_steps_and_restarts() {
        let plan = RootLocationPlan::STANDARD;
        let requested = input(Some(1.0), true);
        let window = requested.root_location_tolerance;
        let checked = MeSessionOptions::new(requested).expect("valid explicit window");
        let resumed = checked.restarted_at(0.5).expect("valid restart");
        for session in [checked, resumed] {
            let start = session.start_time();
            assert_eq!(
                session
                    .root_location
                    .for_interval(&plan, start, start + 1e-12)
                    .to_bits(),
                window.to_bits()
            );
        }
    }

    #[test]
    fn a_live_session_reserves_no_trace_capacity() {
        assert_eq!(trace_capacity(&options(None, false)), 0);
    }

    #[test]
    fn a_batch_session_reserves_one_row_per_output_interval() {
        assert_eq!(trace_capacity(&options(Some(1.0), true)), 11);
    }

    #[test]
    fn an_unbounded_capacity_request_stays_bounded() {
        let mut unbounded = input(Some(1.0e300), true);
        unbounded.output_interval = f64::MIN_POSITIVE;
        let checked = MeSessionOptions::new(unbounded).expect("checked options");
        assert!(trace_capacity(&checked) <= 1 << 22);
    }

    #[test]
    fn restarting_re_proves_the_experiment_ordering() {
        let checked = options(Some(1.0), true);
        assert!(checked.restarted_at(0.5).is_ok());
        assert!(checked.restarted_at(2.0).is_err());
    }
}
