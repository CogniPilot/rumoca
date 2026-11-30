//! The one place a compile phase is run and its instruments fire.
//!
//! Every parse, resolve and model phase in a session goes through
//! [`run_phase`]: it owns the phase observer, the phase timer, the stage
//! counters and the recompute log, so no phase site can run without being
//! recorded. The instruments that fire differ by pipeline, exactly as they
//! did before this owner existed (the counters row in
//! `tests/recompute_counters.rs` pins them): the progress observer fires on
//! the uncached pipeline, the stage build counters on the session's cached
//! stages, and the session times a phase only when its caller asks. The
//! recompute log fires on every phase that does its work, on every path.

use super::compile_phase_timing::{maybe_record_compile_phase_timing, notify_compile_phase};
use super::recompute_log::{RecomputePhase, RecomputeUnit, record_recompute};
use super::*;
use crate::instrumentation::{
    record_dae_model_build, record_document_parse, record_document_parse_duration,
    record_flat_model_build, record_instantiated_model_build, record_standard_resolved_build,
    record_strict_resolved_build, record_typed_model_build,
};

/// Which instruments a phase site fires, besides the recompute log.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct PhaseInstruments {
    /// Notify the thread's compile phase observer (progress reporting).
    observer: bool,
    /// Time the phase.
    timing: bool,
    /// Count a build in the session's stage cache counters.
    stage_counter: bool,
}

impl PhaseInstruments {
    /// The uncached compile pipeline: observer and timing, no cache counters.
    pub(super) const UNCACHED_PIPELINE: Self = Self {
        observer: true,
        timing: true,
        stage_counter: false,
    };

    /// Parsing a workspace document and building a resolved tree: timed, and
    /// counted by their own counters.
    pub(super) const SESSION_INPUT: Self = Self {
        observer: false,
        timing: true,
        stage_counter: false,
    };

    /// A session cache stage: counted as a stage build, and timed only when
    /// the caller records compile timings (a runtime choice per call).
    pub(super) const fn session_stage(record_compile_timings: bool) -> Self {
        Self {
            observer: false,
            timing: record_compile_timings,
            stage_counter: true,
        }
    }
}

/// Run one phase for one unit. `work` returns its output and whether it did
/// the phase's work; a phase that only passes an earlier failure through is
/// not recorded, timed or counted as a build.
pub(super) fn run_phase<T>(
    phase: RecomputePhase,
    unit: impl FnOnce() -> RecomputeUnit,
    instruments: PhaseInstruments,
    work: impl FnOnce() -> (T, bool),
) -> (T, bool) {
    let model_phase = model_phase(phase);
    if phase == RecomputePhase::Parse {
        record_document_parse();
    }
    if instruments.observer
        && let Some(model_phase) = model_phase
    {
        notify_compile_phase(model_phase, CompilePhaseEvent::Started);
    }
    let started = if instruments.timing {
        maybe_start_timer()
    } else {
        None
    };

    let (output, ran) = work();

    if ran {
        match (phase, model_phase) {
            (_, Some(model_phase)) => {
                maybe_record_compile_phase_timing(model_phase, started);
                if instruments.stage_counter {
                    record_stage_build(model_phase);
                }
            }
            (RecomputePhase::Parse, None) => {
                if let Some(elapsed) = maybe_elapsed_duration(started) {
                    record_document_parse_duration(elapsed);
                }
            }
            (RecomputePhase::ResolveStandard, None) => {
                if let Some(elapsed) = maybe_elapsed_duration(started) {
                    record_standard_resolved_build(elapsed);
                }
            }
            (RecomputePhase::ResolveStrict, None) => {
                if let Some(elapsed) = maybe_elapsed_duration(started) {
                    record_strict_resolved_build(elapsed);
                }
            }
            (_, None) => unreachable!("every model phase maps to a FailedPhase"),
        }
        record_recompute(phase, unit);
    }
    if instruments.observer
        && let Some(model_phase) = model_phase
    {
        notify_compile_phase(model_phase, CompilePhaseEvent::Completed);
    }
    (output, ran)
}

/// Run a model phase for `model_name`; see [`run_phase`].
pub(super) fn run_model_phase<T>(
    phase: FailedPhase,
    model_name: &str,
    instruments: PhaseInstruments,
    work: impl FnOnce() -> (T, bool),
) -> (T, bool) {
    run_phase(
        recompute_phase(phase),
        || RecomputeUnit::Model(model_name.to_string()),
        instruments,
        work,
    )
}

fn model_phase(phase: RecomputePhase) -> Option<FailedPhase> {
    match phase {
        RecomputePhase::Instantiate => Some(FailedPhase::Instantiate),
        RecomputePhase::Typecheck => Some(FailedPhase::Typecheck),
        RecomputePhase::Flatten => Some(FailedPhase::Flatten),
        RecomputePhase::ToDae => Some(FailedPhase::ToDae),
        RecomputePhase::Parse | RecomputePhase::ResolveStandard | RecomputePhase::ResolveStrict => {
            None
        }
    }
}

fn recompute_phase(phase: FailedPhase) -> RecomputePhase {
    match phase {
        FailedPhase::Instantiate => RecomputePhase::Instantiate,
        FailedPhase::Typecheck => RecomputePhase::Typecheck,
        FailedPhase::Flatten => RecomputePhase::Flatten,
        FailedPhase::ToDae => RecomputePhase::ToDae,
    }
}

fn record_stage_build(phase: FailedPhase) {
    match phase {
        FailedPhase::Instantiate => record_instantiated_model_build(),
        FailedPhase::Typecheck => record_typed_model_build(),
        FailedPhase::Flatten => record_flat_model_build(),
        FailedPhase::ToDae => record_dae_model_build(),
    }
}
