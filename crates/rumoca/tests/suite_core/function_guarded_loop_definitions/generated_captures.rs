//! Nested capture leaves retain the selected source read owner.
use rumoca::Compiler;
use rumoca_sim::{SimOptions, eval_dae_at};

const SOURCE: &str = include_str!("../../fixtures/function_guarded_loops/SelectedCapture.mo");
const TAIL: &str = include_str!("../../fixtures/function_guarded_loops/SelectedTail.mo");

#[test]
fn nested_generated_capture_reads_a_selected_split_record_scalar() {
    let compiled = Compiler::new()
        .model("SelectedCapture")
        .compile_str(SOURCE, "SelectedCapture.mo")
        .unwrap_or_else(|error| panic!("selected capture source admission: {error}"));
    super::assert_runtime_call_retained(&compiled.dae);
}

#[test]
fn skipped_outer_branch_does_not_capture_an_undefined_inner_condition() {
    let compiled = Compiler::new()
        .model("SelectedTail")
        .compile_str(TAIL, "SelectedTail.mo")
        .expect("the inner condition reads count only for nonempty tails");
    super::assert_runtime_call_retained(&compiled.dae);
    for time in [0.0, 2.0] {
        let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], time).unwrap();
        assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
        assert_eq!(super::solver_value(&probe.report, "active"), 7.0 + time);
        assert_eq!(super::solver_value(&probe.report, "empty"), 0.0);
    }
}

#[test]
fn selected_outer_branch_still_requires_a_defined_inner_condition() {
    let source = TAIL
        .replace("count := size(values, 1) - first + 1;", "")
        .replace("in 1:count loop", "in 1:1 loop");
    let error = Compiler::new()
        .model("SelectedTail")
        .compile_str(&source, "SelectedTail.mo")
        .err()
        .expect("count is read on the selected path");
    super::undefined_source::assert_refusal(
        &error,
        &source,
        "SelectedTail",
        "function element assignment",
        "`tailSum` reads elements of `count` that do not all have a definition",
    );
}
