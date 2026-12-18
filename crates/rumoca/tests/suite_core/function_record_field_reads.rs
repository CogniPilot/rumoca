//! MLS §12.4.4 for a field of a record result: the field is checked where it
//! is read.
//!
//! `Modelica.Media.Water.IF97_Utilities.BaseIF97.Regions.boilingcurve_p`
//! assigns `cv` of its result record in one arm of an `if` and `cp`, `vt`,
//! `vp` in the other, and its callers (`hvl_p(p, boilingcurve_p(p))`,
//! `hvl_dp`, `drhovl_dp`) read only the fields the taken arm assigned. A
//! field the executed path never wrote is returned absent; its assigned
//! state travels with the record through the return and through a
//! whole-record call argument, and reading it fails at that read, on the
//! executed path only. Any other use of the whole record uses every field.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

/// `make` writes one field per arm; `READER` receives the record whole.
const PASSED_ON: &str = r#"
model PassedOn
  record R
    Real a;
    Real b;
  end R;
  function make
    input Real x;
    output R r;
  algorithm
    if x > 0 then
      r.a := x;
    else
      r.b := -x;
    end if;
  end make;
  function pick "reads, in an if expression, the field the same test wrote"
    input Real x;
    input R r;
    output Real y;
  algorithm
    y := if x > 0 then r.a else 10*r.b;
  end pick;
  function pick_statement "the same reads in the arms of an if statement"
    input Real x;
    input R r;
    output Real y;
  algorithm
    if x > 0 then
      y := r.a;
    else
      y := 10*r.b;
    end if;
  end pick_statement;
  function wrong "reads the field the other arm wrote"
    input Real x;
    input R r;
    output Real y;
  algorithm
    y := if x > 0.5 then r.b else r.a;
  end wrong;
  function relay "hands the record on"
    input Real x;
    input R r;
    output Real y;
  algorithm
    y := pick(x, r) + 1;
  end relay;
  Real y = READER(time - 0.25, make(time - 0.25));
end PassedOn;
"#;

/// The whole record bound to a model variable: every field is used.
const BOUND: &str = r#"
model Bound
  record R
    Real a;
    Real b;
  end R;
  function make
    input Real x;
    output R r;
  algorithm
    if x > 0 then
      r.a := x;
    else
      r.b := -x;
    end if;
  end make;
  R r = make(time + 1);
end Bound;
"#;

fn simulate(model: &str, source: &str) -> Result<SimResult, String> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .map_err(|error| error.to_string())
}

fn column<'result>(result: &'result SimResult, name: &str) -> &'result [f64] {
    let index = result
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("{name} is recorded"));
    &result.data[index]
}

/// `y` over the run when the reader takes the field its arm wrote: `-x`
/// scaled by ten before the argument turns positive at t = 0.25, `x` after.
fn assert_reads_the_written_field(reader: &str, offset: f64) {
    let result = simulate("PassedOn", &PASSED_ON.replace("READER", reader))
        .unwrap_or_else(|error| panic!("{reader} reads only written fields: {error}"));
    let y = column(&result, "y");
    for (sample, time) in result.times.iter().enumerate() {
        let x = time - 0.25;
        if x.abs() < 1e-9 {
            continue;
        }
        let expected = if x > 0.0 { x } else { -10.0 * x } + offset;
        assert!(
            (y[sample] - expected).abs() < 1e-9,
            "{reader}: y({time}) = {}, expected {expected}",
            y[sample]
        );
    }
}

#[test]
fn a_field_read_in_an_if_expression_arm_sees_the_value_its_path_wrote() {
    assert_reads_the_written_field("pick", 0.0);
}

#[test]
fn a_field_read_in_an_if_statement_arm_sees_the_value_its_path_wrote() {
    assert_reads_the_written_field("pick_statement", 0.0);
}

#[test]
fn a_record_handed_on_to_a_second_function_keeps_its_field_states() {
    assert_reads_the_written_field("relay", 1.0);
}

#[test]
fn reading_a_field_the_executed_path_never_wrote_fails_at_that_read() {
    // x in (0, 0.5] at t in (0.25, 0.75]: `make` wrote `a`, `wrong` reads it,
    // and before t = 0.25 `make` wrote `b` and `wrong` reads `a`.
    let error = simulate("PassedOn", &PASSED_ON.replace("READER", "wrong"))
        .expect_err("`wrong` reads `r.a` on the path that wrote `r.b`");
    assert!(error.contains("used without a value"), "{error}");
    assert!(error.contains("t=0.0"), "{error}");
}

/// No call hands `make`'s fields on, so nothing is carried: binding the
/// record whole keeps the check at the result.
#[test]
fn binding_the_whole_record_uses_every_field() {
    let error = simulate("Bound", BOUND).expect_err("`r.b` is unwritten for a positive argument");
    assert!(error.contains("`r__b` is used without a value"), "{error}");
}

/// The same functions with a parameter argument, so the checked DAE can be
/// evaluated on its own: the DAE owns where the field state is carried and
/// where it is checked, whatever consumes it afterwards.
fn static_source(reader: &str, argument: f64) -> String {
    PASSED_ON
        .replace("model PassedOn", "model Static")
        .replace("end PassedOn;", "end Static;")
        .replace(
            "Real y = READER(time - 0.25, make(time - 0.25));",
            &format!("parameter Real p = {argument};\n  Real y = {reader}(p, make(p));"),
        )
}

fn compile_dae(model: &str, source: &str) -> std::sync::Arc<rumoca_ir_dae::Dae> {
    Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"))
        .dae
}

/// Evaluate the one call of `reader` in the checked DAE of `Static`.
fn evaluate_reader(reader: &str, argument: f64) -> Result<f64, String> {
    use rumoca_ir_dae as dae;
    compile_dae("Static", &static_source(reader, argument)).inspect(|view| {
        let call = (0..view.expression_count())
            .filter_map(|index| view.expression_id(index))
            .find(|&id| {
                matches!(
                    view.expression(id).expect("dense expression").operation(),
                    dae::ExpressionOperation::Call { function, .. }
                        if view
                            .function(function)
                            .expect("checked callee")
                            .name()
                            .as_str()
                            .ends_with(reader)
                )
            })
            .unwrap_or_else(|| panic!("the model calls {reader}"));
        rumoca_eval_dae::NumericEvaluator::new(view)
            .expression_values(call)
            .map(|values| values.materialize()[0])
            .map_err(|error| error.to_string())
    })
}

#[test]
fn the_dae_carries_the_field_states_to_the_reads_and_checks_them_there() {
    use rumoca_ir_dae as dae;
    compile_dae("Static", &static_source("pick", 0.75)).inspect(|view| {
        let function = |name: &str| {
            (0..view.function_count())
                .filter_map(|index| view.function(view.function_id(index)?))
                .find(|function| function.name().as_str().ends_with(name))
                .unwrap_or_else(|| panic!("{name} is constructed"))
        };
        let carried = function("make")
            .statements()
            .filter(|statement| {
                matches!(statement, dae::FunctionStatementView::CarryAssigned { .. })
            })
            .count();
        let checked = function("make")
            .statements()
            .filter(|statement| {
                matches!(
                    statement,
                    dae::FunctionStatementView::RequireAssigned { .. }
                )
            })
            .count();
        assert_eq!((carried, checked), (2, 0), "both field states are carried");
        assert_eq!(function("pick").absent_parameters(), &[1, 2]);
        assert!(function("make").absent_parameters().is_empty());
        let count = |wanted: fn(&dae::ExpressionOperation<'_>) -> bool| {
            (0..view.expression_count())
                .filter_map(|index| view.expression(view.expression_id(index)?))
                .filter(|node| wanted(&node.operation()))
                .count()
        };
        assert_eq!(
            count(|operation| matches!(operation, dae::ExpressionOperation::PassAssigned { .. })),
            2,
            "the call hands both fields on with their state"
        );
        assert_eq!(
            count(|operation| matches!(
                operation,
                dae::ExpressionOperation::AssignedParameter { checked: true, .. }
            )),
            2,
            "pick reads each field through the checked read"
        );
    });
}

#[test]
fn the_dae_evaluator_reads_the_field_the_executed_path_wrote() {
    for (reader, argument, expected) in [
        ("pick", 0.75, 0.75),
        ("pick", -0.5, 5.0),
        ("pick_statement", 0.75, 0.75),
        ("pick_statement", -0.5, 5.0),
        ("relay", 0.75, 1.75),
        ("relay", -0.5, 6.0),
        ("wrong", 0.25, 0.25),
    ] {
        let value = evaluate_reader(reader, argument)
            .unwrap_or_else(|error| panic!("{reader}({argument}): {error}"));
        assert!(
            (value - expected).abs() < 1e-12,
            "{reader}({argument}) = {value}, expected {expected}"
        );
    }
}

#[test]
fn the_dae_evaluator_fails_at_the_read_of_a_field_the_path_never_wrote() {
    // `make` wrote `a` for a positive argument and `b` otherwise; `wrong`
    // reads the other one.
    for (argument, unwritten) in [(0.75, "r_b"), (-0.5, "r_a")] {
        let error = evaluate_reader("wrong", argument)
            .expect_err("the field read was never written on this path");
        assert!(
            error.contains(&format!("`{unwritten}` is used without a value")),
            "wrong({argument}): {error}"
        );
    }
}

#[test]
fn the_template_context_projects_the_carried_field_states() {
    let dae = compile_dae("Static", &static_source("pick", 0.75));
    let context = rumoca_phase_codegen::dae_template_json(&dae).expect("the checked DAE projects");
    let expressions = context["expressions"]
        .as_array()
        .expect("the template context lists every expression");
    let of_kind = |kind: &str| {
        expressions
            .iter()
            .filter(|expression| expression["operation"]["kind"] == kind)
            .collect::<Vec<_>>()
    };
    let passes = of_kind("pass_assigned");
    assert_eq!(passes.len(), 2, "the call forwards both fields");
    assert!(
        passes
            .iter()
            .all(|pass| pass["operation"]["operand"].is_u64()),
        "{passes:?}"
    );
    let reads = of_kind("assigned_parameter");
    assert_eq!(reads.len(), 2, "pick reads each field");
    assert!(
        reads.iter().all(|read| read["operation"]["checked"] == true
            && read["operation"]["function"].is_u64()
            && read["operation"]["ordinal"].is_u64()),
        "{reads:?}"
    );
}

/// A state demoted by a constraint rebuilds the whole DAE, functions
/// included: `make` keeps carrying its two field states unchecked.
const DEMOTED: &str = r#"
model Demoted
  record R
    Real a;
    Real b;
  end R;
  function make
    input Real x;
    output R r;
  algorithm
    if x > 0 then
      r.a := x;
    else
      r.b := -x;
    end if;
  end make;
  function first
    input R r;
    output Real y;
  algorithm
    y := 2*r.a;
  end first;
  parameter Real p = 1.5;
  parameter Real k = first(make(p));
  Real x;
  Real v;
equation
  der(x) = v;
  x = sin(time)*k;
end Demoted;
"#;

fn carried_statements(dae: &rumoca_ir_dae::Dae, name: &str) -> usize {
    use rumoca_ir_dae as dae;
    dae.inspect(|view| {
        (0..view.function_count())
            .filter_map(|index| view.function(view.function_id(index)?))
            .find(|function| function.name().as_str().ends_with(name))
            .unwrap_or_else(|| panic!("{name} is constructed"))
            .statements()
            .filter(|statement| {
                matches!(statement, dae::FunctionStatementView::CarryAssigned { .. })
            })
            .count()
    })
}

#[test]
fn index_reduction_rebuilds_a_function_that_carries_field_states() {
    let dae = compile_dae("Demoted", DEMOTED);
    assert_eq!(carried_statements(&dae, "make"), 2);
    let prepared = rumoca_phase_structural::prepare_for_solve(&dae)
        .unwrap_or_else(|error| panic!("the constraint demotes x: {error}"));
    assert!(
        !std::ptr::eq(prepared.as_dae(), &*dae),
        "the demotion rebuilt the DAE"
    );
    assert_eq!(carried_statements(prepared.as_dae(), "make"), 2);
}

/// Differentiation admits no carried field state, so a constraint whose
/// derivative would pass through one is not reduced: it is refused.
#[test]
fn a_constraint_through_a_carried_field_state_is_not_differentiated() {
    let source = DEMOTED
        .replace("  parameter Real k = first(make(p));\n", "")
        .replace("x = sin(time)*k;", "x = sin(time)*first(make(p));");
    let dae = compile_dae("Demoted", &source);
    let error = match rumoca_phase_structural::prepare_for_solve(&dae) {
        Ok(_) => panic!("the constraint differentiates through a carried field state"),
        Err(error) => error.to_string(),
    };
    assert!(error.contains("structurally singular"), "{error}");
}

/// `hl` reads one field of the record `make` returns, as MSL's `hl_p(p) =
/// hvl_p(p, boilingcurve_p(p))` does, and its supplied derivative reads the
/// field its own arm wrote (`noDerivative = r`, MLS 3.7 §12.7.1): the fields
/// are handed on, not differentiated. `x` is preferred over `U = x^2`, so the
/// derivative is needed to reduce the index.
const PREFERRED: &str = r#"
model Preferred
  record R
    Real h;
    Real a;
    Real b;
  end R;
  function make
    input Real x;
    output R r;
  algorithm
    r.h := x*x;
    if x > 1.2 then
      r.a := 2*x;
    else
      r.b := -2*x;
    end if;
  end make;
  function hl
    input Real x;
    output Real h;
  algorithm
    h := hvl(x, make(x));
    annotation(Inline = true);
  end hl;
  function hvl
    input Real x;
    input R r;
    output Real h;
  algorithm
    h := r.h;
    annotation(derivative(noDerivative = r) = hvl_der, Inline = false, LateInline = true);
  end hvl;
  function hvl_der
    input Real x;
    input R r;
    input Real x_der;
    output Real h_der;
  algorithm
    if x > 1.2 then
      h_der := READ*x_der;
    else
      h_der := -r.b*x_der;
    end if;
    annotation(Inline = true);
  end hvl_der;
  Real x(start = 1, stateSelect = StateSelect.prefer);
  Real U;
equation
  der(U) = 1;
  U = hl(x);
initial equation
  x = 1;
end Preferred;
"#;

/// The preferred state is selected by differentiating through the supplied
/// derivative, and the solution is exact on both arms: `U = x^2`, `der(U) = 1`
/// and `x(0) = 1` give `x = sqrt(1 + t)`, which passes 1.2 at t = 0.44.
#[test]
fn a_supplied_derivative_receives_the_field_states_of_its_function() {
    let source = PREFERRED.replace("READ", "r.a");
    assert_eq!(
        super::state_select_priorities::integrated(&source, "Preferred"),
        ["x"]
    );
    let result = simulate("Preferred", &source).expect("the preferred state integrates");
    let x = column(&result, "x");
    for (sample, time) in result.times.iter().enumerate() {
        let expected = (1.0 + time).sqrt();
        assert!(
            (x[sample] - expected).abs() < 1e-5,
            "x({time}) = {}, expected {expected}",
            x[sample]
        );
    }
}

/// The record reaches the call with the supplied derivative through a
/// function differentiated by its body, which passes it on: `hl(x) = mid(x,
/// make(x))`, `mid(x, r) = hvl(x, r)`. Differentiating `mid` hands the forward
/// it received to `hvl_der` unchanged. The preferred state is selected and the
/// solution is exact, as OpenModelica gives (x(1) = 1.41422). MSL does not use
/// this shape yet.
#[test]
fn a_function_differentiated_through_its_body_passes_a_field_state_on() {
    let source = PREFERRED
        .replace("READ", "r.a")
        .replace(
            "  function hl\n",
            "  function mid\n    input Real x;\n    input R r;\n    output Real h;\n  algorithm\n    h := hvl(x, r);\n  end mid;\n  function hl\n",
        )
        .replace("h := hvl(x, make(x));", "h := mid(x, make(x));");
    assert!(source.contains("mid(x, make(x))"), "the fixture changed");
    assert_eq!(
        super::state_select_priorities::integrated(&source, "Preferred"),
        ["x"]
    );
    let result = simulate("Preferred", &source).expect("the preferred state integrates");
    let x = column(&result, "x");
    for (sample, time) in result.times.iter().enumerate() {
        let expected = (1.0 + time).sqrt();
        assert!(
            (x[sample] - expected).abs() < 1e-5,
            "x({time}) = {}, expected {expected}",
            x[sample]
        );
    }
}

/// The derivative's reads are checked like any other: one that reads the
/// field the other arm wrote fails at that read, when its path executes.
#[test]
fn a_supplied_derivative_that_reads_an_unwritten_field_fails_at_that_read() {
    let error = simulate("Preferred", &PREFERRED.replace("READ", "(-r.b)"))
        .expect_err("above 1.2 `make` wrote `a` and the derivative reads `b`");
    assert!(error.contains("used without a value"), "{error}");
}

/// The C FMI targets have no calling convention for a carried field state, so
/// a model whose call hands one across is refused by name at code generation
/// rather than generated without the check at the read (#686).
#[test]
fn the_c_fmi_targets_refuse_a_call_that_carries_field_states() {
    for reader in ["pick", "relay"] {
        let compiled = Compiler::new()
            .model("PassedOn")
            .compile_str(&PASSED_ON.replace("READER", reader), "PassedOn.mo")
            .unwrap_or_else(|error| panic!("PassedOn compiles: {error:?}"));
        for target in ["fmi3", "fmi2"] {
            let error = match rumoca::render_target_files(&compiled, "PassedOn", target, None) {
                Ok(_) => panic!("{reader}, {target}: a carried field state has no C form"),
                Err(error) => format!("{error:#}"),
            };
            assert!(
                error.contains(
                    "a record field checked where it is read (#686) is not supported by the C \
                     FMI execution profile"
                ),
                "{reader}, {target}: {error}"
            );
        }
    }
}

/// So is `cuda-ode`. Its printer has a form for each assigned-state operation,
/// so the refusal is the entry all Solve text renderers share, located at the
/// call that carries the field states across.
#[test]
fn cuda_ode_refuses_a_call_that_carries_field_states_at_the_call() {
    let source = PASSED_ON.replace("READER", "pick");
    let compiled = Compiler::new()
        .model("PassedOn")
        .compile_str(&source, "PassedOn.mo")
        .unwrap_or_else(|error| panic!("PassedOn compiles: {error:?}"));
    let error = rumoca::render_target_files(&compiled, "PassedOn", "cuda-ode", None)
        .expect_err("cuda-ode: a carried field state has no generated form");
    let located =
        error.chain().find_map(
            |cause| match cause.downcast_ref::<rumoca::CompilerError>() {
                Some(rumoca::CompilerError::TemplateError(
                    rumoca_phase_codegen::CodegenError::DaePreparationFailed { message, span },
                )) => Some((message.clone(), *span)),
                _ => None,
            },
        );
    let Some((message, Some(span))) = located else {
        panic!("the refusal lost its source location: {error:#}");
    };
    assert!(
        message.starts_with("unsupported-feature:call_assigned_states:")
            && message.contains("(#686)"),
        "{message}"
    );
    let call = &source[span.start.0..span.end.0];
    assert!(call.contains("pick("), "the refusal points at {call:?}");
}

/// Two coupled algebraic rows, each reading a carried field through its own
/// call, are solved together: their residual and Jacobian rows are
/// selectable programs that a whole-block call reaches through one call
/// batch (#683). The field states cross every one of those calls.
const COUPLED: &str = r#"
model Coupled
  record R
    Real a;
    Real b;
  end R;
  function make
    input Real x;
    output R r;
  algorithm
    if x > 0 then
      r.a := x;
    else
      r.b := -x;
    end if;
  end make;
  function pick
    input Real x;
    input R r;
    output Real y;
  algorithm
    y := if x > 0 then r.a else 10*r.b;
  end pick;
  Real y1;
  Real y2;
equation
  y1 + 0.1*y2 = pick(time - 0.25, make(time - 0.25));
  y2 - 0.1*y1 = pick(time - 0.5, make(time - 0.5));
end Coupled;
"#;

#[test]
fn coupled_rows_solved_through_one_batch_keep_their_field_states() {
    let result = simulate("Coupled", COUPLED).unwrap_or_else(|error| panic!("{error}"));
    let (y1, y2) = (column(&result, "y1"), column(&result, "y2"));
    let picked = |x: f64| if x > 0.0 { x } else { -10.0 * x };
    for (sample, time) in result.times.iter().enumerate() {
        let (a, b) = (picked(time - 0.25), picked(time - 0.5));
        if (time - 0.25).abs() < 1e-9 || (time - 0.5).abs() < 1e-9 {
            continue;
        }
        // y1 + 0.1 y2 = a and y2 - 0.1 y1 = b.
        let expected = ((a - 0.1 * b) / 1.01, (b + 0.1 * a) / 1.01);
        assert!(
            (y1[sample] - expected.0).abs() < 1e-6 && (y2[sample] - expected.1).abs() < 1e-6,
            "t = {time}: (y1, y2) = ({}, {}), expected {expected:?}",
            y1[sample],
            y2[sample]
        );
    }
}
