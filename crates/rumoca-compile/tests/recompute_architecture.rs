//! Every compile phase runs through the one phase owner, so none can run
//! without being recorded in the recompute log. Checked in source:
//!
//! * the phase instruments (observer notify, phase timing, stage build
//!   counters, resolve and parse counters) are called only from
//!   `session/phase_run.rs`;
//! * the raw phase work is called only from its one wrapper in
//!   `session/compile_support.rs`, which runs it through the owner;
//! * every hand-off to rayon in the session (parallel iterators, `join`,
//!   `scope`, `spawn`, any `rayon::` path) carries the caller's recompute capture;
//! * every `std::thread` scope in the session spawns only a named result
//!   consumer, which runs no phase.

use std::fs;
use std::path::{Path, PathBuf};

const OWNER: &str = "session/phase_run.rs";
const WRAPPERS: &str = "session/compile_support.rs";

/// Instruments only the phase owner may call (their definitions live in
/// `instrumentation.rs` and `session/compile_phase_timing.rs`).
const INSTRUMENTS: &[&str] = &[
    "notify_compile_phase(",
    "maybe_record_compile_phase_timing(",
    "record_instantiated_model_build(",
    "record_typed_model_build(",
    "record_flat_model_build(",
    "record_dae_model_build(",
    "record_standard_resolved_build(",
    "record_strict_resolved_build(",
    "record_document_parse(",
    "record_document_parse_duration(",
];
const INSTRUMENT_DEFINITIONS: &[&str] = &["instrumentation.rs", "session/compile_phase_timing.rs"];

/// Every way the session can hand work to rayon: any `par_*` or `into_par_*`
/// method (rayon's parallel iterator and slice methods all start so), and any
/// `rayon::` path (`join`, `scope`, `in_place_scope`, `spawn`, the `_fifo`
/// forms, and any later one, including a `use` that imports one). Each
/// occurrence must carry the recompute capture to the work it hands over.
const PARALLEL_FORMS: &[&str] = &[".par_", ".into_par_", "rayon::"];

/// `rayon::` paths that hand over no work: the prelude import (its methods are
/// counted as `par_*` calls) and the pool builder.
const NOT_A_HAND_OFF: &[&str] = &["rayon::prelude", "rayon::ThreadPoolBuilder"];

/// The `std::thread` scopes in the session, each by file and the one result
/// consumer it spawns. A consumer drains finished phase results and runs no
/// phase, so it needs no capture. Any other use of `std::thread` in the session
/// (a spawn, a scope, a `use`, an alias) has no entry here and fails the scan.
const THREAD_CONSUMERS: &[(&str, &str)] = &[
    ("session/compiled_source_root.rs", "drain_compile_results("),
    (
        "session/compile_support.rs",
        "finalize_strict_compile_report_from_policy_results(",
    ),
];

/// Raw phase work, each called exactly once, from its wrapper.
const RAW_PHASES: &[&str] = &[
    "instantiate_model_with_outcome_options(",
    "typed_model_outcome_from_instantiated(",
    "flat_model_outcome_from_typed(",
    "dae_model_outcome_from_flat(",
];

fn src_root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("src")
}

/// Production sources as (path relative to src, text), test modules excluded.
fn production_sources() -> Vec<(String, String)> {
    fn walk(dir: &Path, root: &Path, out: &mut Vec<(String, String)>) {
        for entry in fs::read_dir(dir).expect("read source directory") {
            let path = entry.expect("directory entry").path();
            let relative = path
                .strip_prefix(root)
                .expect("under src")
                .to_string_lossy()
                .replace('\\', "/");
            let in_tests = relative.split('/').any(|part| part == "tests");
            if path.is_dir() && !in_tests {
                walk(&path, root, out);
            } else if !path.is_dir()
                && relative.ends_with(".rs")
                && !relative.ends_with("tests.rs")
                && !relative.ends_with("_tests.rs")
            {
                out.push((relative, fs::read_to_string(&path).expect("read source")));
            }
        }
    }
    let root = src_root();
    let mut out = Vec::new();
    walk(&root, &root, &mut out);
    out.sort();
    out
}

/// Uses of `std::thread` in code (comments stripped): every path segment
/// `thread`, so `std::thread::scope`, `use std::thread as t` and
/// `use std::{thread}` all count, as does `thread::spawn` after a glob
/// `use std::*`. A re-export of `std::thread` under another name, made
/// outside the session, would not.
fn thread_paths(text: &str) -> usize {
    let ident = |c: char| c.is_alphanumeric() || c == '_';
    text.lines()
        .map(|line| line.split("//").next().unwrap_or(""))
        .map(|code| {
            code.match_indices("thread")
                .filter(|(at, _)| {
                    let before = code[..*at].chars().next_back();
                    let after = code[at + "thread".len()..].chars().next();
                    !before.is_some_and(ident) && !after.is_some_and(ident)
                })
                .count()
        })
        .sum()
}

/// Calls of `name` in `text`, not counting its definition (`fn name(`).
fn calls(text: &str, name: &str) -> usize {
    text.match_indices(name)
        .filter(|(at, _)| {
            let before = &text[..*at];
            let preceded_by_ident = before
                .chars()
                .next_back()
                .is_some_and(|c| c.is_alphanumeric() || c == '_');
            !preceded_by_ident && !before.ends_with("fn ")
        })
        .count()
}

#[test]
fn phase_instruments_are_called_only_by_the_phase_owner() {
    let mut stray = Vec::new();
    for (path, text) in production_sources() {
        if path == OWNER || INSTRUMENT_DEFINITIONS.contains(&path.as_str()) {
            continue;
        }
        for name in INSTRUMENTS {
            let count = calls(&text, name);
            if count > 0 {
                stray.push(format!("{path}: {name} x{count}"));
            }
        }
    }
    assert!(
        stray.is_empty(),
        "phase instruments outside {OWNER}: {stray:#?}"
    );
}

#[test]
fn raw_phase_work_runs_only_inside_its_wrapper() {
    for name in RAW_PHASES {
        let sites: Vec<_> = production_sources()
            .into_iter()
            .map(|(path, text)| (path, calls(&text, name)))
            .filter(|(_, count)| *count > 0)
            .collect();
        assert_eq!(
            sites,
            vec![(WRAPPERS.to_string(), 1)],
            "{name} must be called once, from its phase wrapper"
        );
    }
}

#[test]
fn every_parallel_iterator_in_the_session_carries_the_capture() {
    for (path, text) in production_sources() {
        if !path.starts_with("session") {
            continue;
        }
        let count =
            |forms: &[&str]| -> usize { forms.iter().map(|form| text.matches(form).count()).sum() };
        let parallel = count(PARALLEL_FORMS) - count(NOT_A_HAND_OFF);
        let carried =
            calls(&text, "in_current_capture(") + calls(&text, "in_current_capture_with(");
        assert_eq!(
            parallel, carried,
            "{path}: {parallel} hand-offs to rayon, {carried} carry the recompute capture"
        );
    }
}

#[test]
fn every_thread_in_the_session_spawns_only_a_named_result_consumer() {
    for (path, text) in production_sources() {
        if !path.starts_with("session") {
            continue;
        }
        let consumers: Vec<&str> = THREAD_CONSUMERS
            .iter()
            .filter(|(file, _)| *file == path)
            .map(|(_, consumer)| *consumer)
            .collect();
        let threads = thread_paths(&text);
        let spawns = text.matches("scope.spawn(").count();
        assert_eq!(
            (threads, spawns),
            (consumers.len(), consumers.len()),
            "{path}: {threads} std::thread paths and {spawns} scoped spawns, {} named result consumers",
            consumers.len()
        );
        let compact: String = text.split_whitespace().collect();
        for consumer in consumers {
            assert!(
                compact.contains(&format!("scope.spawn(move||{consumer}"))
                    || compact.contains(&format!("scope.spawn(move||{{{consumer}")),
                "{path}: its thread scope must spawn {consumer}..) and nothing else"
            );
        }
    }
}
