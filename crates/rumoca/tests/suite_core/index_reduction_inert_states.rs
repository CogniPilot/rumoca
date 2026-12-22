//! SPEC_0040 STRUCT-T04: a state whose derivative only a coefficient proven
//! zero multiplies is declared algebraic.
//!
//! `im` is differentiated, but its only derivative read is scaled by the final
//! parameter `k = 0`, so no equation determines `der(im)`, while `4*im = 3*w`
//! and `w = k*i` determine `im` itself. This is the shape of an MSL
//! FundamentalWave converter whose orientation is zero.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimSolverMode, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
model InertState
  function scaled
    input Real a;
    input Real b;
    output Real y;
  algorithm
    y := a*b;
    annotation(Inline = true);
  end scaled;
  final parameter Real k = 0;
  Real i;
  Real v;
  Real w;
  Real re;
  Real im;
equation
  v = sin(time) - i;
  re = 2*i;
  w = k*i;
  4*im = 3*w;
  v = der(re) + scaled(k, der(im));
end InertState;
"#;

/// `v = der(re) = 2*der(i)` and `v = sin(time) - i` give
/// `2*der(i) + i = sin(time)`, `i(0) = 0`.
fn expected_current(t: f64) -> f64 {
    (t.sin() - 2.0 * t.cos() + 2.0 * (-t / 2.0).exp()) / 5.0
}

fn check(source: &str) {
    let compiled = Compiler::new()
        .model("InertState")
        .compile_str(source, "inert_state.mo")
        .unwrap();
    for solver_mode in [SimSolverMode::Bdf, SimSolverMode::RkLike] {
        let result = simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end: 2.0,
                dt: Some(0.1),
                solver_mode,
                ..Default::default()
            },
        )
        .unwrap_or_else(|error| panic!("{solver_mode:?}: {error}"));
        let column = |name: &str| {
            let index = result.names.iter().position(|n| n == name).unwrap();
            &result.data[index]
        };
        for (k, &t) in result.times.iter().enumerate() {
            let i = expected_current(t);
            for (name, expected) in [("i", i), ("re", 2.0 * i), ("im", 0.0), ("w", 0.0)] {
                let actual = column(name)[k];
                assert!(
                    (actual - expected).abs() < 1e-4,
                    "{solver_mode:?}: {name}({t}) = {actual}, expected {expected}"
                );
            }
        }
    }
}

#[test]
fn derivative_scaled_by_a_zero_inlined_call_argument_is_not_a_state() {
    check(SOURCE);
}

#[test]
fn derivative_scaled_by_a_zero_factor_is_not_a_state() {
    check(&SOURCE.replace("scaled(k, der(im))", "k*der(im)"));
}

/// The coefficient is an algebraic whose own equation makes it zero wherever
/// it has a value: a product with the zero factor `k`, a quotient with such a
/// numerator, and their sum, around calls that stay calls (the shape of the
/// junction capacitances of an MSL `NPN` whose transit times and zero-bias
/// capacitances are zero). The equation still evaluates the calls.
#[test]
fn derivative_scaled_by_an_algebraic_zero_through_calls_is_not_a_state() {
    let source = SOURCE
        .replace(
            "  end scaled;\n",
            "  end scaled;\n  function growth\n    input Real a;\n    output Real y;\n  algorithm\n    y := exp(a);\n  end growth;\n",
        )
        .replace("  Real im;\n", "  Real im;\n  Real c;\n")
        .replace(
            "equation\n  v = sin",
            "equation\n  c = smooth(1, k*i/(2 + i*i)*growth(i) + k*growth(i));\n  v = sin",
        )
        .replace("scaled(k, der(im))", "c*der(im)");
    check(&source);
}

/// `im` whose derivative an initial equation or a delay source reads. `4*im =
/// 3*w` with `w = k*i` and `k = 0` is a constraint index reduction
/// differentiates, which derives `der(im) = 3/4*k*der(i) = 0`: the read is
/// covered by a derivation, not assumed zero, and the model solves.
fn with_derivative_reader(reader: Reader, determining: &str) -> String {
    let source = SOURCE.replace("4*im = 3*w;", determining);
    match reader {
        Reader::InitialEquation => source.replace(
            "equation\n  v = sin",
            "initial equation\n  der(im) = 0;\nequation\n  v = sin",
        ),
        Reader::Delay(delay) => source
            .replace("  Real im;\n", "  Real im;\n  Real y;\n")
            .replace(
                "equation\n  v = sin",
                &format!("equation\n  y = {delay};\n  v = sin"),
            ),
    }
}

#[derive(Clone, Copy)]
enum Reader {
    InitialEquation,
    Delay(&'static str),
}

const DELAYS: [&str; 2] = [
    "delay(der(im), 0.1)",
    "delay(der(im), 0.1 + 0.05*sin(time), 0.2)",
];

fn simulate(source: &str) -> Result<rumoca_sim::SimResult, String> {
    let compiled = Compiler::new()
        .model("InertState")
        .compile_str(source, "inert_state_reader.mo")
        .unwrap();
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..Default::default()
        },
    )
    .map_err(|error| error.to_string())
}

/// The solution of the derivative-reading models: `i` as the analytic
/// current, `im` zero, and the read derivative (delayed or not) zero.
fn assert_solved(result: &rumoca_sim::SimResult, what: &str) {
    let column = |name: &str| {
        let index = result.names.iter().position(|n| n == name).unwrap();
        &result.data[index]
    };
    for (k, &t) in result.times.iter().enumerate() {
        let i = expected_current(t);
        for (name, expected) in [("i", i), ("im", 0.0)] {
            let actual = column(name)[k];
            assert!(
                (actual - expected).abs() < 1e-4,
                "{what}: {name}({t}) = {actual}, expected {expected}"
            );
        }
        if let Some(index) = result.names.iter().position(|n| n == "y") {
            assert!(result.data[index][k].abs() < 1e-9, "{what}: y({t})");
        }
    }
}

/// An initial equation reading `der(im)` is satisfied by the derivative the
/// differentiated constraint gives.
#[test]
fn derivative_read_by_an_initial_equation_is_derived_from_the_constraint() {
    let source = with_derivative_reader(Reader::InitialEquation, "4*im = 3*w;");
    let result = simulate(&source).unwrap_or_else(|error| panic!("{error}"));
    assert_solved(&result, "initial equation");
}

/// A delay source reading `der(im)` delays the derived zero.
#[test]
fn derivative_read_by_a_delay_source_is_derived_from_the_constraint() {
    for delay in DELAYS {
        let source = with_derivative_reader(Reader::Delay(delay), "4*im = 3*w;");
        let result = simulate(&source).unwrap_or_else(|error| panic!("{delay}: {error}"));
        assert_solved(&result, delay);
    }
}

/// `im` determined through a function index reduction cannot differentiate
/// (a loop, no derivative annotation). No proof covers the read of
/// `der(im)`, so the state is kept and the system stays singular rather than
/// reading that derivative as zero (SPEC_0040 STRUCT-T04).
const UNDERIVABLE: &str = "4*im = 3*w + looped(i);";

fn with_looped(source: String) -> String {
    source.replace(
        "  end scaled;\n",
        "  end scaled;\n  function looped\n    input Real x;\n    output Real y;\n  algorithm\n    y := 0;\n    for j in 1:3 loop\n      y := y + x / j;\n    end for;\n  end looped;\n",
    )
}

#[test]
fn an_underivable_derivative_read_by_an_initial_equation_keeps_the_state() {
    let source = with_looped(with_derivative_reader(Reader::InitialEquation, UNDERIVABLE));
    let error = simulate(&source).expect_err("an underivable read keeps the state");
    assert!(error.contains("singular"), "{error}");
}

#[test]
fn an_underivable_derivative_read_by_a_delay_source_keeps_the_state() {
    for delay in DELAYS {
        let source = with_looped(with_derivative_reader(Reader::Delay(delay), UNDERIVABLE));
        let error = simulate(&source).expect_err("an underivable read keeps the state");
        assert!(error.contains("singular"), "{delay}: {error}");
    }
}

/// With `k` a tunable parameter, `scaled(k, der(im))` is not a zero-coefficient
/// read at all: `im` is an ordinary state whose derivative the constraint gives,
/// and the model solves with `k = 0` as it would with any other value.
#[test]
fn a_tunable_zero_factor_leaves_an_ordinary_state_that_solves() {
    let source = with_derivative_reader(Reader::InitialEquation, "4*im = 3*w;")
        .replace("final parameter Real k = 0;", "parameter Real k = 0;");
    assert!(
        source.contains("  parameter Real k = 0;"),
        "the fixture changed"
    );
    let result = simulate(&source).unwrap_or_else(|error| panic!("{error}"));
    assert_solved(&result, "tunable k");
}

/// An inert derivative has an empty source column, yet index reduction can
/// still match it: differentiating `4*im = 3*w` gives a row that reads
/// `der(im)`, so the reducer prepares the system with `im` still a state, and
/// the demotion applies only to a system the reducer leaves singular.
#[test]
fn index_reduction_can_match_an_inert_derivative_through_a_differentiated_row() {
    let compiled = Compiler::new()
        .model("InertState")
        .compile_str(SOURCE, "inert_state.mo")
        .unwrap();
    let lowered = rumoca_sim::lower_dae_for_simulation(&compiled.dae, &SimOptions::default())
        .expect("InertState lowers through Solve IR");
    let states = lowered.state_scalar_count();
    let slot = lowered.problem.layout.binding("im");
    assert!(
        matches!(slot, Some(rumoca_ir_solve::ScalarSlot::Y { index, .. }) if index < states),
        "`im` stays a state: {slot:?} with {states} state scalars"
    );
}
