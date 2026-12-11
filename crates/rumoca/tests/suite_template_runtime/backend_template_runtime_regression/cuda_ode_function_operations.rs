//! cuda-ode prints each function body into its lane kernel. A body that
//! keeps its locals as ordered assigned state has no printed form there, so
//! the model is refused at the call before any file is written.

use rumoca::{Compiler, CompilerError};

const SOURCE: &str = include_str!("../../fixtures/function_guarded_loops/LazyAssignment.mo");

fn compiled(model: &str) -> rumoca::CompilationResult {
    Compiler::new()
        .model(model)
        .compile_str(SOURCE, "LazyAssignment.mo")
        .expect("the compiler accepts the model")
}

#[test]
fn a_function_with_conditionally_assigned_locals_is_refused_at_its_call() {
    let error = rumoca::render_target_files(
        &compiled("LazyOrderedOnly"),
        "LazyOrderedOnly",
        "cuda-ode",
        None,
    )
    .expect_err("a lane kernel has no form for conditionally assigned locals");
    let Some(CompilerError::SourceDiagnosticsError {
        diagnostics,
        source_map,
        ..
    }) = error.downcast_ref::<CompilerError>()
    else {
        panic!("the refusal lost its source diagnostic: {error:#}");
    };
    let [diagnostic] = diagnostics.as_slice() else {
        panic!("one refusal, got {}", diagnostics.len());
    };
    assert!(
        diagnostic
            .message
            .starts_with("unsupported-feature:lane.op.AssignedConditional:"),
        "{}",
        diagnostic.message
    );
    let [label] = diagnostic.labels.as_slice() else {
        panic!("one label, got {}", diagnostic.labels.len());
    };
    let (_, text) = source_map
        .get_source(label.span.source)
        .expect("the label's source is in the map");
    assert_eq!(
        &text[label.span.start.0..label.span.end.0],
        "Lazy.Ordered(values,enabled)"
    );
}

#[test]
fn a_function_without_assigned_state_still_renders() {
    let files =
        rumoca::render_target_files(&compiled("LazyBodyOnly"), "LazyBodyOnly", "cuda-ode", None)
            .expect("a body of plain operations is printed");
    assert!(
        files
            .iter()
            .any(|file| file.content.contains("LazyBodyOnly_pure_"))
    );
}
