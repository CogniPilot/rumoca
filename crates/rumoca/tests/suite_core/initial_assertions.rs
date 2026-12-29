//! MLS §8.3.7 and §3.7.4.4 at initialization: an assertion is part of the
//! model the user wrote, so it is checked at the initialization solution, the
//! point `homotopy` reaches at `lambda = 1`. The simplified points before it
//! are not that model: a broken assertion there says nothing while the solve
//! goes on, and leads the error when the solve stops there.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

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

/// `checked(x)` refuses `x <= 0.5`; every model below reads it once.
const CHECKED: &str = r#"
  function checked
    input Real x;
    output Real y;
  algorithm
    assert(x > 0.5, "x must exceed 0.5");
    y := x;
  end checked;
"#;

fn model(name: &str, equation: &str) -> String {
    format!(
        "model {name}\n{CHECKED}\n  Real x(start = 1);\n  Real y;\nequation\n  {equation}\n  y = checked(x);\nend {name};\n"
    )
}

#[test]
fn a_start_point_that_breaks_an_assertion_still_simulates() {
    // The simplified equation puts x at 0.1, where `checked` refuses; the
    // actual one puts it at 2, where it holds.
    let source = model("SimplifiedBreaks", "0 = homotopy(x - 2, x - 0.1);");
    let result = simulate("SimplifiedBreaks", &source)
        .unwrap_or_else(|error| panic!("the solution keeps the assertion: {error}"));
    let x = &result.data[result
        .names
        .iter()
        .position(|name| name == "x")
        .expect("x is recorded")];
    assert!(
        (x[0] - 2.0).abs() < 1e-6,
        "x starts at the actual root: {x:?}"
    );
}

#[test]
fn a_failed_continuation_leads_with_the_assertion_broken_where_it_stopped() {
    // `x*x + 1` has no real root, so the continuation stops part way, at a
    // point where x is negative and `checked` refuses.
    let source = model("NoActualRoot", "0 = homotopy(x*x + 1, x - 0.1);");
    let error = simulate("NoActualRoot", &source).expect_err("x*x + 1 = 0 has no real root");
    assert!(
        error.contains("assertion failed where the solve stopped: "),
        "the error says where it was read: {error}"
    );
    assert!(
        error.contains("x must exceed 0.5"),
        "the error names the assertion: {error}"
    );
}

#[test]
fn a_solution_that_breaks_an_assertion_fails_once() {
    // Here the actual equation is the one at x = 0.1: the solution itself is
    // refused, by the check after initialization, and only there.
    let source = model("ActualBreaks", "0 = homotopy(x - 0.1, x - 2);");
    let error = simulate("ActualBreaks", &source).expect_err("the solution breaks the assertion");
    assert_eq!(
        error.matches("x must exceed 0.5").count(),
        1,
        "the assertion is reported once: {error}"
    );
    assert!(
        !error.contains("where the solve stopped"),
        "a solution is not a stopping point: {error}"
    );
}

#[test]
fn an_assertion_reading_outside_the_stopped_row_is_not_asked() {
    // `z` comes from its own equation, which the failing `x` row does not
    // read, and `z > 0.5` is broken there too. Only the assertion confined to
    // the stopped row's reads may lead the error.
    let source = format!(
        "model OutsideRead\n{CHECKED}\n  Real x(start = 1);\n  Real y;\n  Real z(start = 0);\n\
         equation\n  0 = homotopy(x*x + 1, x - 0.1);\n  y = checked(x);\n  z + sin(z) = 0.1;\n  \
         assert(z > 0.5, \"z must exceed 0.5\");\nend OutsideRead;\n"
    );
    let error = simulate("OutsideRead", &source).expect_err("x*x + 1 = 0 has no real root");
    assert!(
        error.contains("x must exceed 0.5"),
        "the row's own assertion leads: {error}"
    );
    assert!(
        !error.contains("z must exceed 0.5"),
        "an assertion reading outside the stopped row is not asked: {error}"
    );
}

/// The bounds of a Real parameter are inclusive and checked against its
/// initialization solution, even if its start is outside them (MLS §4.9.1).
#[test]
fn unfixed_real_parameter_obeys_its_declared_limits() {
    for (value, limit) in [
        (-1, Some("p.min")),
        (0, None),
        (3, None),
        (4, Some("p.max")),
    ] {
        let source = format!(
            "model Limits
               type Bounded = Real(min=0);
               parameter Real ceiling=3;
               parameter Bounded p(max=ceiling, start=-1, fixed=false);
               Real y=p;
             initial equation
               p={value};
             end Limits;"
        );
        let result = simulate("Limits", &source);
        if let Some(limit) = limit {
            let error = result.expect_err("parameter outside the declared limits");
            assert!(
                error.contains("Variable value out of limit") && error.contains(limit),
                "{error}"
            );
        } else {
            result.unwrap_or_else(|error| panic!("p={value} is admissible: {error}"));
        }
    }
}
