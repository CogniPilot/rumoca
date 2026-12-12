//! MLS 3.7 §3.7.4: `der` applies to the element it is given. An array whose
//! elements are differentiated only in part has states among those elements
//! and algebraic variables among the rest (GitHub #808).

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, SimSolverMode, simulate_dae_with_diagnostics};

/// A staggered grid: the inner flow is a state, the boundary flows are given.
const GIVEN: &str = "model E
  Real Q[3](start = {0, 0.5, 0}, fixed = {false, true, false});
  Real H[2](each start = 1, each fixed = true);
equation
  Q[1] = 1;
  Q[3] = 2 + time;
  der(Q[2]) = H[1] - H[2];
  der(H[1]) = Q[1] - Q[2];
  der(H[2]) = Q[2] - Q[3];
end E;
";

/// The issue's model: the boundary flows are inputs.
const INPUTS: &str = "model D
  input Real u1;
  input Real u3;
  Real Q[3];
  Real H[2](each start = 1, each fixed = true);
equation
  Q[1] = u1;
  Q[3] = u3;
  der(Q[2]) = H[1] - H[2];
  der(H[1]) = Q[1] - Q[2];
  der(H[2]) = Q[2] - Q[3];
end D;
";

fn value_at(sim: &SimResult, name: &str, t: f64) -> f64 {
    let index = sim
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("trace should contain `{name}`; names={:?}", sim.names));
    let mut result = sim.data[index][0];
    for (sample, &time) in sim.times.iter().enumerate() {
        if time <= t + 1.0e-9 {
            result = sim.data[index][sample];
        }
    }
    result
}

/// OpenModelica a96aa1a, tolerance 1e-10, on the same model.
#[test]
fn an_array_differentiated_in_part_simulates_as_openmodelica() {
    let compiled = Compiler::new()
        .model("E")
        .compile_str(GIVEN, "partly_differentiated.mo")
        .unwrap_or_else(|error| panic!("E should compile: {error}"));
    let expected = [
        (0.5, "Q[1]", 1.0),
        (0.5, "Q[2]", 0.7600740600812905),
        (0.5, "Q[3]", 2.5),
        (0.5, "H[1]", 1.2068015357096167),
        (0.5, "H[2]", 0.1681984642903825),
        (1.0, "Q[2]", 1.494828306783085),
        (1.0, "H[1]", 1.1594700742829032),
        (1.0, "H[2]", -0.6594700742828984),
    ];
    for mode in [SimSolverMode::RkLike, SimSolverMode::Bdf] {
        let sim = simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end: 1.0,
                dt: Some(0.05),
                solver_mode: mode,
                ..SimOptions::default()
            },
        )
        .unwrap_or_else(|error| panic!("E should simulate on {mode:?}: {error}"));
        for (time, name, value) in expected {
            let got = value_at(&sim, name, time);
            assert!(
                (got - value).abs() < 1.0e-4,
                "{mode:?} {name}({time}) = {got}, OpenModelica {value}"
            );
        }
    }
}

/// The issue's model, with inputs, exports to FMI 3 (it was EL005,
/// structurally singular, since all of Q was taken for states).
#[test]
fn the_issue_model_with_inputs_exports_to_fmi3() {
    let compiled = Compiler::new()
        .model("D")
        .compile_str(INPUTS, "partly_differentiated_inputs.mo")
        .unwrap_or_else(|error| panic!("D should compile: {error}"));
    let files = rumoca::render_target_files(&compiled, "D", "fmi3", None)
        .unwrap_or_else(|error| panic!("D should export to fmi3: {error:#}"));
    assert!(files.iter().any(|file| file.path == "modelDescription.xml"));
}

/// An array differentiated as a whole, or not at all, stays one variable.
#[test]
fn an_array_differentiated_whole_or_not_at_all_is_left_as_it_is() {
    let compiled = Compiler::new()
        .model("W")
        .compile_str(
            "model W\n  Real x[3](each start = 1, each fixed = true);\n  Real y[2];\nequation\n  der(x) = -x;\n  y = {x[1], x[2] + x[3]};\nend W;\n",
            "whole.mo",
        )
        .unwrap_or_else(|error| panic!("W should compile: {error}"));
    let names: Vec<String> = compiled
        .flat
        .variables
        .keys()
        .map(|name| name.as_str().to_string())
        .collect();
    assert!(
        names.iter().any(|name| name == "x") && names.iter().any(|name| name == "y"),
        "{names:?}"
    );
    assert!(
        !names
            .iter()
            .any(|name| name.starts_with("x[") || name.starts_with("y[")),
        "{names:?}"
    );
}

fn refusal(source: &str) -> String {
    Compiler::new()
        .model("R")
        .compile_str(source, "refused.mo")
        .err()
        .map(|error| format!("{error:?}"))
        .expect("R must be refused")
}

/// An element of a partly differentiated array chosen at run time cannot be
/// one of its element variables, so the use is refused by the array's name.
#[test]
fn an_element_chosen_at_run_time_is_refused_by_name() {
    let error = refusal(
        "model R\n  Real Q[3](each start = 0, each fixed = true);\n  Integer k(start = 1, fixed = true);\n  Real y;\nequation\n  Q[1] = 1;\n  Q[3] = 2;\n  der(Q[2]) = 1 - Q[2];\n  when time > 0.5 then\n    k = 3;\n  end when;\n  y = Q[k];\nend R;\n",
    );
    assert!(
        error.contains("`Q` is differentiated only in part") && error.contains("not a constant"),
        "{error}"
    );
}

/// A when-clause that reinitializes an element is not rewritten to the
/// element variables, so it is refused by the array's name.
#[test]
fn a_partly_differentiated_array_in_a_when_clause_is_refused_by_name() {
    let error = refusal(
        "model R\n  Real Q[3](each start = 0, each fixed = true);\nequation\n  Q[1] = 1;\n  Q[3] = 2;\n  der(Q[2]) = 1;\n  when Q[2] > 0.5 then\n    reinit(Q[2], 0);\n  end when;\nend R;\n",
    );
    assert!(
        error.contains("`Q` is differentiated only in part")
            && error.contains("algorithm or a when-clause"),
        "{error}"
    );
}

#[test]
fn a_runtime_derivative_index_is_refused_before_array_role_lowering() {
    let error = refusal(
        "model R
  input Integer k(min=2, max=3);
  input Real boundary;
  Real Q[3];
initial equation
  Q[1] = 0;
  Q[k] = 0;
equation
  der(Q[1]) = 3;
  der(Q[k]) = 1;
  Q[5-k] = boundary;
end R;",
    );
    assert!(
        error.contains("`Q` is differentiated only in part")
            && error.contains("a derivative subscript depends on a runtime expression"),
        "{error}"
    );
}

#[test]
fn a_structured_loop_binder_keeps_its_derivative_family() {
    let compiled = Compiler::new()
        .model("LoopDerivative")
        .compile_str(
            "model LoopDerivative
  input Real boundary;
  Real Q[3];
initial equation
  for i in 1:2 loop
    Q[i] = 0;
  end for;
equation
  for i in 1:2 loop
    der(Q[i]) = i;
  end for;
  Q[3] = boundary;
end LoopDerivative;",
            "loop_derivative.mo",
        )
        .unwrap_or_else(|error| panic!("loop derivative should compile: {error:#}"));
    assert!(compiled.flat.structured_equations.iter().any(|family| {
        family.domain.binders.iter().any(|binder| {
            matches!(
                binder.provenance,
                rumoca_core::IndexBinderProvenance::Source(_)
            )
        })
    }));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            initial_inputs: vec![("boundary".into(), 5.0)],
            t_end: 0.1,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("loop derivative should simulate: {error:#}"));
    for (name, expected) in [("Q[1]", 0.1), ("Q[2]", 0.2), ("Q[3]", 5.0)] {
        assert!(
            (value_at(&result, name, 0.1) - expected).abs() < 1e-8,
            "{name}"
        );
    }
}

/// A subscript fixed at translation, here a parameter expression, picks its
/// element variable as the literal subscript would.
#[test]
fn a_parameter_expression_subscript_picks_its_element() {
    let source = |last: &str| {
        format!(
            "model B\n  parameter Integer n = 2;\n  Real Q[n + 1];\n  Real H(start = 1, fixed = true);\nequation\n  Q[1] = 1;\n  der(Q[2]) = H - Q[2];\n  {last} = 2 * Q[2];\n  der(H) = Q[1] - {last};\nend B;\n"
        )
    };
    let simulate = |source: String| {
        let compiled = Compiler::new()
            .model("B")
            .compile_str(&source, "parameter_subscript.mo")
            .unwrap_or_else(|error| panic!("B should compile: {error}"));
        rumoca::render_target_files(&compiled, "B", "fmi3", None)
            .unwrap_or_else(|error| panic!("B should export to fmi3: {error:#}"));
        simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end: 1.0,
                dt: Some(0.1),
                ..SimOptions::default()
            },
        )
        .unwrap_or_else(|error| panic!("B should simulate: {error}"))
    };
    let folded = simulate(source("Q[n + 1]"));
    let literal = simulate(source("Q[3]"));
    for name in ["Q[2]", "Q[3]", "H"] {
        let (got, want) = (value_at(&folded, name, 1.0), value_at(&literal, name, 1.0));
        assert!(
            (got - want).abs() < 1.0e-9,
            "{name}(1) = {got}, literal {want}"
        );
    }
}

/// A slice with bounds fixed at translation is the array of its element
/// variables.
#[test]
fn a_slice_fixed_at_translation_is_the_array_of_its_elements() {
    let compiled = Compiler::new()
        .model("S")
        .compile_str(
            "model S\n  parameter Integer n = 3;\n  input Real u;\n  Real Q[n + 1];\n  Real H[n](each start = 1, each fixed = true);\ninitial equation\n  Q[2:n] = fill(u, n - 1);\nequation\n  Q[1] = u;\n  Q[4] = 2 * H[3];\n  der(Q[2]) = H[2] - H[1] - Q[2];\n  der(Q[3]) = H[3] - H[2] - Q[3];\n  der(H[1]) = Q[1] - Q[2];\n  der(H[2]) = Q[2] - Q[3];\n  der(H[3]) = Q[3] - Q[4];\nend S;\n",
            "slice.mo",
        )
        .unwrap_or_else(|error| panic!("S should compile: {error}"));
    let sim = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            initial_inputs: vec![("u".into(), 0.5)],
            t_end: 0.1,
            dt: Some(0.05),
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("S should simulate: {error}"));
    for name in ["Q[2]", "Q[3]"] {
        let got = value_at(&sim, name, 0.0);
        assert!((got - 0.5).abs() < 1.0e-9, "{name}(0) = {got}");
    }
}

/// Attributes given by a parameter array, or by an expression of one, give
/// each element variable its own element: `s[2]` for `start = s`, and the
/// expression indexed for `start = 2 * h`.
#[test]
fn element_attributes_bound_to_array_expressions_take_their_element() {
    let source = "model P
  parameter Real s[3] = {0, 0.5, 0};
  parameter Real h[3] = {0, 0.25, 0};
  Real Q[3](start = s, fixed = {false, true, false});
  Real G[3](start = 2 * h, fixed = {false, true, false});
  Real H[2](each start = 1, each fixed = true);
equation
  Q[1] = 1;
  Q[3] = 2 + time;
  der(Q[2]) = H[1] - H[2];
  der(H[1]) = Q[1] - Q[2];
  der(H[2]) = Q[2] - Q[3];
  G[1] = 0;
  G[3] = 0;
  der(G[2]) = 0;
end P;
";
    let compiled = Compiler::new()
        .model("P")
        .compile_str(source, "partly_differentiated_attributes.mo")
        .unwrap_or_else(|error| panic!("P should compile: {error:#}"));
    let sim = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.5,
            dt: Some(0.05),
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("P should simulate: {error:#}"));
    for (time, name, value) in [
        (0.0, "Q[2]", 0.5),
        (0.5, "Q[2]", 0.7600740600812905),
        (0.5, "H[2]", 0.1681984642903825),
        (0.0, "G[2]", 0.5),
        (0.5, "G[2]", 0.5),
    ] {
        let got = value_at(&sim, name, time);
        assert!(
            (got - value).abs() < 1.0e-4,
            "{name}({time}) = {got}, expected {value}"
        );
    }
}
