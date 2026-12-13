//! An assertion in a branch of an if-equation whose condition is not known at
//! translation is checked while its branch is taken (MLS 3.7 §8.3.4, §8.3.7):
//! it used to be dropped without a word, and the run went on past a failed
//! check.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

/// Simulate `model`, whose `equation` section is `equations` with
/// `der(x) = 1` and `x(start = 0)`, to t = 1.
fn simulate(model: &str, equations: &str) -> Result<(), String> {
    let source = format!(
        "model {model}\n  Real x(start = 0, fixed = true);\nequation\n  der(x) = 1;\n{equations}\nend {model};\n"
    );
    let compiled = Compiler::new()
        .model(model)
        .compile_str(&source, "Checks.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .map(|_| ())
    .map_err(|error| error.to_string())
}

#[test]
fn an_assert_in_a_taken_branch_stops_the_run() {
    let error = simulate(
        "Taken",
        "  if time > 0.25 then\n    assert(x < 0.5, \"x reached 0.5\");\n  end if;",
    )
    .expect_err("x passes 0.5 while the branch is taken");
    assert!(error.contains("x reached 0.5"), "{error}");
}

#[test]
fn an_assert_in_a_branch_never_taken_does_not() {
    simulate(
        "NeverTaken",
        "  if time > 2 then\n    assert(x < 0.5, \"x reached 0.5\");\n  end if;",
    )
    .expect("the branch is never taken, so its assertion never checks");
}

#[test]
fn an_assert_in_the_else_branch_checks_only_where_no_branch_before_holds() {
    // The else branch is taken until t = 0.75; x passes 0.5 at t = 0.5.
    let error = simulate(
        "ElseTaken",
        "  if time > 0.75 then\n  else\n    assert(x < 0.5, \"x reached 0.5 in else\");\n  end if;",
    )
    .expect_err("x passes 0.5 while the else branch is taken");
    assert!(error.contains("x reached 0.5 in else"), "{error}");
    // Taken only before x reaches 0.5, so it never fails.
    simulate(
        "ElseUntaken",
        "  if time > 0.25 then\n  else\n    assert(x < 0.5, \"x reached 0.5 in else\");\n  end if;",
    )
    .expect("the else branch is left before x reaches 0.5");
}

#[test]
fn an_earlier_branch_masks_a_later_one() {
    // The second branch's condition holds from t = 0.1, but the first holds
    // from t = 0 and is taken instead, so the second's assertion never checks.
    simulate(
        "Masked",
        "  if time >= 0 then\n  elseif time > 0.1 then\n    assert(x < 0.05, \"masked\");\n  end if;",
    )
    .expect("the second branch is never taken");
}
