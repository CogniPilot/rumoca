//! Failure boundaries of the library function projection. Numerical checks
//! are in Rumoca.Tests.ArrayKernelTests.

use super::{Session, builtin_template_source, render_library_functions};
use rumoca_compile::compile::FlatModel;

fn compile(body: &str) -> FlatModel {
    let source = format!(
        "function transform
           input Real a[:];
           output Real b[size(a,1)];
         algorithm
           {body}
         end transform;
         model Probe
           input Real v[3];
           Real x[3];
         equation
           x = transform(v);
         end Probe;"
    );
    flat(&source)
}

fn flat(source: &str) -> FlatModel {
    let mut session = Session::new(Default::default());
    session.add_document("Probe.mo", source).unwrap();
    session
        .compile_model_flat_strict_reachable_uncached_with_recovery_detailed("Probe")
        .unwrap()
}

#[test]
fn one_specialization_cannot_prove_two_independent_axes_equal() {
    // Both inputs happen to have length 3 at the call in Probe. The
    // standalone procedure must be sound over its own formal dimensions.
    let model = flat(
        "function innerProduct
           input Real a[:]; input Real b[size(a,1)]; output Real result;
         algorithm result := a[1]*b[1];
         end innerProduct;
         function transform
           input Real a[:]; input Real b[:]; output Real result;
         algorithm result := innerProduct(a,b);
         end transform;
         model Probe input Real a[3]; input Real b[3];
           Real result = transform(a,b);
         end Probe;",
    );
    refused(&model, "argument-extent");
}

#[test]
fn a_non_contiguous_row_cannot_be_passed_as_a_whole_column() {
    let model = flat(
        "function first
           input Real a[:]; output Real result;
         algorithm result := a[1];
         end first;
         function transform
           input Real a[:,:]; output Real result;
         algorithm result := first(a[1,:]);
         end transform;
         model Probe input Real a[3,3]; Real result = transform(a); end Probe;",
    );
    refused(&model, "index-slice");
}

fn refused(model: &FlatModel, fact: &str) {
    let template = builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    let error = render_library_functions(model, &[("transform", "test")], template)
        .unwrap_err()
        .to_string();
    assert!(
        error.contains(&format!("library-function.{fact}")),
        "{error}"
    );
}

#[test]
fn transferred_input_has_no_readable_alias() {
    refused(&compile("b := a; b[1] := a[2];"), "unavailable-value");
}

#[test]
fn zero_iterations_and_missing_branches_do_not_define_a_result() {
    refused(
        &compile("for k in 1:size(a,1) loop b := fill(1.0,size(a,1)); end for;"),
        "unassigned-output",
    );
    refused(
        &compile("if size(a,1) > 0 then b := fill(1.0,size(a,1)); end if;"),
        "unassigned-output",
    );
}

#[test]
fn unsupported_stride_and_wrong_shape_fail_before_printing() {
    refused(
        &compile("b := a; for k in 1:2:size(a,1) loop b[k] := 0.0; end for;"),
        "range-step",
    );
    let mut model = compile("b := a;");
    let function = model.functions.values_mut().next().unwrap();
    function.inputs[0].shape_expr.clear();
    refused(&model, "formal-rank");
}

#[test]
fn absent_identity_cannot_be_recovered_from_the_spelling() {
    let mut model = compile("b := a;");
    model.functions.values_mut().next().unwrap().inputs[0].def_id = None;
    refused(&model, "missing-declaration");
}

#[test]
fn a_recursive_call_is_rejected_before_emission() {
    let model = compile("b := transform(a);");
    // Array calls outside the supported transfers are rejected independently
    // of recursion. A scalar call must also have a finite dependency order.
    refused(&model, "array-initializer");
    let mut session = Session::new(Default::default());
    session
        .add_document(
            "Recursive.mo",
            "function transform input Real x; output Real y;
       algorithm y := if x > 0 then transform(x - 1) else 1; end transform;
       model Probe input Real x; Real y = transform(x); end Probe;",
        )
        .unwrap();
    let model = session
        .compile_model_flat_strict_reachable_uncached_with_recovery_detailed("Probe")
        .unwrap();
    refused(&model, "recursion");
}
