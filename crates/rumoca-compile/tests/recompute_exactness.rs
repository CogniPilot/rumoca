//! Which phases a compile recomputes after each kind of edit, recorded by the
//! recompute log and asserted exactly: no more and no fewer.
//!
//! The sets pin today's behaviour, over-recompilation included. Each entry
//! that a later step of the incremental plan removes names that step, so a
//! change to what recompiles has to change an expected set on purpose.

mod common;

use std::collections::BTreeSet;

use common::*;
use rumoca_compile::compile::{
    ParsedSourceDocument, RecomputeEvent, RecomputePhase, RecomputeUnit, Session, SourceRootKind,
    capture_recomputes, recompute_set,
};

use RecomputePhase::{Parse, ResolveStrict};
use rumoca_compile::compile::FailedPhase::{Flatten, Instantiate, ToDae, Typecheck};

fn file(uri: &str, phase: RecomputePhase) -> RecomputeEvent {
    RecomputeEvent::new(phase, RecomputeUnit::File(uri.to_string()))
}

fn program(phase: RecomputePhase) -> RecomputeEvent {
    RecomputeEvent::new(phase, RecomputeUnit::Program)
}

fn model_stages(model: &str) -> Vec<RecomputeEvent> {
    [Instantiate, Typecheck, Flatten, ToDae]
        .into_iter()
        .map(|phase| {
            RecomputeEvent::new(
                RecomputePhase::Model(phase),
                RecomputeUnit::Model(model.to_string()),
            )
        })
        .collect()
}

fn set(events: impl IntoIterator<Item = RecomputeEvent>) -> BTreeSet<RecomputeEvent> {
    events.into_iter().collect()
}

/// A warm session over the fixture, then `edit` and a recompile of the model
/// inside one capture. Returns what the capture recorded.
fn recomputed_after(edit: impl FnOnce(&mut Session)) -> Vec<RecomputeEvent> {
    let mut session = session();
    let cold = session.compile_model_strict_reachable_with_recovery(MODEL);
    assert!(cold.failures.is_empty(), "{:?}", cold.failures);
    let (report, events) = capture_recomputes(|| {
        edit(&mut session);
        session.compile_model_strict_reachable_with_recovery(MODEL)
    });
    assert!(report.failures.is_empty(), "{:?}", report.failures);
    events
}

/// Today any parsed edit that is not a no-op rebuilds the whole program
/// (step 5, per-unit resolve), and every model whose dependency source hash
/// changed rebuilds every stage (step 3, normalized fingerprints, and step 4,
/// the interface/body split).
fn edit_in_m_closure(uri: &str) -> BTreeSet<RecomputeEvent> {
    let mut expected = set([file(uri, Parse), program(ResolveStrict)]);
    expected.extend(model_stages(MODEL));
    expected
}

#[test]
fn no_edit_recomputes_nothing() {
    let events = recomputed_after(|_| {});
    assert_eq!(recompute_set(&events), set([]));
}

#[test]
fn whitespace_inside_a_dependency_rebuilds_its_dependents() {
    // Over-recompile: step 3 hashes a normalized token stream instead of bytes.
    let events = recomputed_after(|session| {
        session.update_document(
            B_URI,
            &edit(B, "  Real x(start = 1);", "  Real x(start = 1);  "),
        );
    });
    assert_eq!(recompute_set(&events), edit_in_m_closure(B_URI));
}

#[test]
fn a_comment_inside_a_dependency_rebuilds_its_dependents() {
    // Over-recompile: step 3 drops comments from the class hash.
    let events = recomputed_after(|session| {
        session.update_document(
            B_URI,
            &edit(B, "  Real x(start = 1);", "  Real x(start = 1); // x"),
        );
    });
    assert_eq!(recompute_set(&events), edit_in_m_closure(B_URI));
}

#[test]
fn a_body_edit_in_a_dependency_rebuilds_its_dependents() {
    // M instantiates Res, so a body edit there does reach M's DAE; step 4
    // keeps this set and narrows the ones that do not inline the body.
    let events = recomputed_after(|session| {
        session.update_document(B_URI, &edit(B, "-x * par.R", "-2 * x * par.R"));
    });
    assert_eq!(recompute_set(&events), edit_in_m_closure(B_URI));
}

#[test]
fn an_interface_edit_in_a_dependency_rebuilds_its_dependents() {
    let events = recomputed_after(|session| {
        session.update_document(
            B_URI,
            &edit(B, "  Real R = 2;", "  Real R = 2;\n  Real C = 3;"),
        );
    });
    assert_eq!(recompute_set(&events), edit_in_m_closure(B_URI));
}

#[test]
fn an_edit_to_an_unrelated_file_rebuilds_the_program_only() {
    // Over-recompile: step 5 re-resolves only the edited unit.
    let events = recomputed_after(|session| {
        session.update_document(C_URI, &edit(C, "u = 2", "u = 3"));
    });
    assert_eq!(
        recompute_set(&events),
        set([file(C_URI, Parse), program(ResolveStrict)])
    );
}

#[test]
fn an_edit_to_a_file_merged_earlier_rebuilds_the_program_only() {
    // Over-recompile: step 5. Step 1 makes the reused stages' ids stable.
    let events = recomputed_after(|session| {
        session.update_document(A_URI, &edit(A, "k = 1", "k = 2"));
    });
    assert_eq!(
        recompute_set(&events),
        set([file(A_URI, Parse), program(ResolveStrict)])
    );
}

#[test]
fn a_body_edit_in_a_library_class_rebuilds_its_dependents() {
    // The library is not a workspace document, so it is not parsed by the
    // session: its new text arrives already parsed.
    let events = recomputed_after(|session| {
        let library = ParsedSourceDocument::parse(LIB_URI, edit(LIB, "0.5 * i", "0.25 * i"))
            .expect("parse the library");
        session.replace_in_memory_source_set(
            "external::lib",
            SourceRootKind::External,
            vec![library],
            None,
        );
    });
    let mut expected = set([program(ResolveStrict)]);
    expected.extend(model_stages(MODEL));
    assert_eq!(recompute_set(&events), expected);
}

#[test]
fn each_phase_is_recorded_once_per_unit() {
    let events = recomputed_after(|session| {
        session.update_document(B_URI, &edit(B, "-x * par.R", "-2 * x * par.R"));
    });
    assert_eq!(events.len(), recompute_set(&events).len(), "{events:?}");
}

/// Every public compile entry point records each phase of a cold model
/// compile exactly once: no phase site runs outside the recompute log.
#[test]
fn every_compile_entry_point_records_each_model_phase_once() {
    type Entry = fn(&mut Session);
    let entries: [(&str, Entry); 6] = [
        ("compile_model", |s| {
            s.compile_model(MODEL).expect("compiles");
        }),
        ("compile_model_phases", |s| {
            s.compile_model_phases(MODEL).expect("compiles");
        }),
        ("compile_model_strict_reachable_with_recovery", |s| {
            let report = s.compile_model_strict_reachable_with_recovery(MODEL);
            assert!(report.failures.is_empty(), "{:?}", report.failures);
        }),
        (
            "compile_model_dae_strict_reachable_uncached_with_recovery",
            |s| {
                s.compile_model_dae_strict_reachable_uncached_with_recovery(MODEL)
                    .expect("compiles");
            },
        ),
        ("compile_models_parallel", |s| {
            s.compile_models_parallel(&[MODEL]).expect("compiles");
        }),
        ("compile_all_parallel", |s| {
            s.compile_all_parallel().expect("compiles");
        }),
    ];
    for (name, entry) in entries {
        let mut session = session();
        let ((), events) = capture_recomputes(|| entry(&mut session));
        let m_events: Vec<_> = events
            .iter()
            .filter(|event| event.unit == RecomputeUnit::Model(MODEL.to_string()))
            .cloned()
            .collect();
        let mut sorted = m_events.clone();
        sorted.sort();
        let mut expected = model_stages(MODEL);
        expected.sort();
        assert_eq!(sorted, expected, "{name}: {events:?}");
    }
}

/// Parallel compiles run their models on rayon workers; the workers record
/// into the capture of the thread that started the compile.
#[test]
fn models_compiled_on_worker_threads_are_recorded_in_the_callers_capture() {
    let pool = rayon::ThreadPoolBuilder::new()
        .num_threads(4)
        .build()
        .expect("four-thread pool");
    let mut session = session();
    let models = ["M", "Res", "Other", "Unrelated"];
    // `install` runs on a pool thread, so the capture is opened there; the
    // models then run on the pool's other threads.
    let ((), events) = pool.install(|| {
        capture_recomputes(|| {
            session.compile_models_parallel(&models).expect("compiles");
        })
    });
    for model in models {
        for stage in model_stages(model) {
            assert!(events.contains(&stage), "{stage:?} missing: {events:?}");
        }
    }
}

/// Concurrent compiles in different captures, or in none, never leak into
/// each other's logs.
#[test]
fn captures_on_concurrent_threads_hold_only_their_own_work() {
    let barrier = std::sync::Barrier::new(3);
    let (left, right) = std::thread::scope(|scope| {
        let in_capture = |model: &'static str| {
            let barrier = &barrier;
            move || {
                let mut session = session();
                barrier.wait();
                capture_recomputes(|| compile(&mut session, model)).1
            }
        };
        let left = scope.spawn(in_capture("M"));
        let right = scope.spawn(in_capture("Other"));
        scope.spawn(|| {
            let mut session = session();
            barrier.wait();
            session.compile_model("Unrelated").expect("compiles");
        });
        (left.join().expect("left"), right.join().expect("right"))
    });
    let models = |events: &[RecomputeEvent]| -> BTreeSet<RecomputeUnit> {
        events
            .iter()
            .filter(|event| matches!(event.unit, RecomputeUnit::Model(_)))
            .map(|event| event.unit.clone())
            .collect()
    };
    assert_eq!(models(&left), set_of_model("M"), "{left:?}");
    assert_eq!(models(&right), set_of_model("Other"), "{right:?}");
}

fn compile(session: &mut Session, model: &str) {
    session.compile_model(model).expect("compiles");
}

fn set_of_model(model: &str) -> BTreeSet<RecomputeUnit> {
    BTreeSet::from([RecomputeUnit::Model(model.to_string())])
}
