//! The stage counters and phase timing calls on the recompute fixture, through
//! each compile entry point. The expected values were measured on the code
//! before the recompute log existed, so moving every phase site onto one owner
//! must leave them unchanged. This binary holds one test: the counters are
//! process-wide, and no other test may run beside it.

mod common;

use std::cell::RefCell;
use std::rc::Rc;

use rumoca_compile::compile::{
    CompilePhaseEvent, FailedPhase, RecomputePhase, SemanticDiagnosticsMode, capture_recomputes,
    compile_phase_timing_stats, install_compile_phase_observer, reset_compile_phase_timing_stats,
    reset_session_cache_stats, session_cache_stats,
};

/// The counters one step moved, in a fixed order.
fn step(label: &str, run: impl FnOnce()) -> String {
    reset_session_cache_stats();
    reset_compile_phase_timing_stats();
    let observed = Rc::new(RefCell::new(0u64));
    let seen = observed.clone();
    let guard = install_compile_phase_observer(move |_, event| {
        if event == CompilePhaseEvent::Completed {
            *seen.borrow_mut() += 1;
        }
    });
    run();
    drop(guard);
    let s = session_cache_stats();
    let t = compile_phase_timing_stats();
    format!(
        "{label}: parse={} resolve_std={} resolve_strict={} \
         inst={}/{}/{} typed={}/{}/{} flat={}/{}/{} dae={}/{}/{} \
         timing={},{},{},{} observer={}",
        s.document_parse_calls,
        s.standard_resolved_builds,
        s.strict_resolved_builds,
        s.instantiated_model_builds,
        s.instantiated_model_cache_hits,
        s.instantiated_model_cache_misses,
        s.typed_model_builds,
        s.typed_model_cache_hits,
        s.typed_model_cache_misses,
        s.flat_model_builds,
        s.flat_model_cache_hits,
        s.flat_model_cache_misses,
        s.dae_model_builds,
        s.dae_model_cache_hits,
        s.dae_model_cache_misses,
        t.instantiate.calls,
        t.typecheck.calls,
        t.flatten.calls,
        t.todae.calls,
        observed.borrow(),
    )
}

#[test]
fn moving_phase_sites_onto_one_owner_leaves_every_counter_unchanged() {
    use common::*;
    let mut session = session();
    let mut lines = Vec::new();
    lines.push(step("compile_model cold", || {
        session.compile_model(MODEL).expect("M compiles");
    }));
    lines.push(step("compile_model warm", || {
        session.compile_model(MODEL).expect("M compiles");
    }));
    lines.push(step("strict reachable after a body edit", || {
        session.update_document(B_URI, &edit(B, "-x * par.R", "-2 * x * par.R"));
        let report = session.compile_model_strict_reachable_with_recovery(MODEL);
        assert!(report.failures.is_empty(), "{:?}", report.failures);
    }));
    lines.push(step("strict reachable warm", || {
        session.compile_model_strict_reachable_with_recovery(MODEL);
    }));
    lines.push(step("dae uncached", || {
        session
            .compile_model_dae_strict_reachable_uncached_with_recovery(MODEL)
            .expect("M compiles uncached");
    }));
    // The observer is thread-local; a one-thread pool keeps every item off
    // the calling thread, so its count does not depend on rayon scheduling.
    let pool = rayon::ThreadPoolBuilder::new()
        .num_threads(1)
        .build()
        .expect("one-thread pool");
    lines.push(step("models parallel", || {
        pool.install(|| {
            session
                .compile_models_parallel(&["M", "Other"])
                .expect("models compile");
        });
    }));
    lines.push(step("model stage diagnostics", || {
        session.update_document(C_URI, &edit(C, "u = 2", "u = 3"));
        let _ = session.semantic_diagnostics_query(MODEL, SemanticDiagnosticsMode::Save);
    }));
    // The session path with phase timing off: diagnostics rebuild the typed
    // model after an edit to its own file, and record no phase timing.
    lines.push(step("model stage diagnostics after a body edit", || {
        session.update_document(B_URI, &edit(B, "-x * par.R", "-3 * x * par.R"));
        let _ = session.semantic_diagnostics_query(MODEL, SemanticDiagnosticsMode::Save);
    }));
    // Same process, after the pinned steps: the log agrees with the counters.
    log_matches_the_build_counters();
    let actual = lines.join("\n");
    // Measured on the code before the recompute log, unchanged since.
    let expected = MEASURED_ON_THE_BASE.trim_end();
    assert_eq!(actual, expected, "\n--- actual ---\n{actual}\n");
}

/// The recompute log and the stage build counters see the same builds.
fn log_matches_the_build_counters() {
    let mut session = common::session();
    reset_session_cache_stats();
    let ((), events) = capture_recomputes(|| {
        session.compile_model(common::MODEL).expect("M compiles");
    });
    let s = session_cache_stats();
    let count = |phase: RecomputePhase| events.iter().filter(|e| e.phase == phase).count() as u64;
    assert_eq!(
        [
            count(RecomputePhase::Model(FailedPhase::Instantiate)),
            count(RecomputePhase::Model(FailedPhase::Typecheck)),
            count(RecomputePhase::Model(FailedPhase::Flatten)),
            count(RecomputePhase::Model(FailedPhase::ToDae)),
            count(RecomputePhase::ResolveStandard),
        ],
        [
            s.instantiated_model_builds,
            s.typed_model_builds,
            s.flat_model_builds,
            s.dae_model_builds,
            s.standard_resolved_builds,
        ],
        "{events:?}"
    );
}

const MEASURED_ON_THE_BASE: &str = "\
compile_model cold: parse=0 resolve_std=1 resolve_strict=0 inst=1/0/1 typed=1/0/1 flat=1/0/1 dae=1/0/1 timing=1,1,1,1 observer=0
compile_model warm: parse=0 resolve_std=0 resolve_strict=0 inst=0/0/0 typed=0/0/0 flat=0/0/0 dae=0/1/0 timing=0,0,0,0 observer=0
strict reachable after a body edit: parse=1 resolve_std=0 resolve_strict=1 inst=1/0/1 typed=1/0/1 flat=1/0/1 dae=1/0/1 timing=1,1,1,1 observer=0
strict reachable warm: parse=0 resolve_std=0 resolve_strict=0 inst=0/0/0 typed=0/0/0 flat=0/0/0 dae=0/1/0 timing=0,0,0,0 observer=0
dae uncached: parse=0 resolve_std=0 resolve_strict=0 inst=0/0/0 typed=0/0/0 flat=0/0/0 dae=0/0/0 timing=1,1,1,1 observer=4
models parallel: parse=0 resolve_std=1 resolve_strict=0 inst=1/0/1 typed=1/0/1 flat=1/0/1 dae=1/0/1 timing=2,2,2,2 observer=0
model stage diagnostics: parse=1 resolve_std=0 resolve_strict=0 inst=0/0/0 typed=0/1/0 flat=0/0/0 dae=0/1/0 timing=0,0,0,0 observer=0
model stage diagnostics after a body edit: parse=1 resolve_std=0 resolve_strict=0 inst=1/0/1 typed=1/1/1 flat=1/0/1 dae=1/0/1 timing=0,0,0,0 observer=0
";
