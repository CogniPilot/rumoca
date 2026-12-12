//! MLS §3.7.2 and §8.5: `floor`, `ceil`, `integer` and `div` change only at
//! events, where their argument reaches an integer. The issued root of each
//! occurrence is on the side the step's exact value puts it: positive exactly
//! when the step of the exact ratio is odd.
//!
//! The sine alone cannot place an exact integer: `sin(n*pi)` in doubles is a
//! few ulps off zero with the sign it had before `n`. Each case evaluates the
//! issued root at the times its ratio `10*time - 4.5` is exactly -1.5, -1,
//! ..., 1.5, and compares the side with the parity of the step there.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, lower_dae_for_simulation};

/// The positive side of the root at `time`, as issued.
fn issued_side(model: &str, source: &str, time: f64) -> bool {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .unwrap_or_else(|error| panic!("{model} compiles: {error:#}"));
    let lowered = lower_dae_for_simulation(&compiled.dae, &SimOptions::default()).unwrap();
    let runtime = rumoca_solver::SolveRuntime::new(&lowered).unwrap();
    let roots = runtime
        .eval_root_conditions(time, &lowered.initial_y, &lowered.parameters, 1e-10, 64)
        .unwrap();
    assert_eq!(roots.len(), 1, "{model}: one root");
    roots[0] > 0.0
}

/// The times at which `10*time - 4.5` is exactly each listed ratio.
const POINTS: [(f64, f64); 7] = [
    (0.3, -1.5),
    (0.35, -1.0),
    (0.4, -0.5),
    (0.45, 0.0),
    (0.5, 0.5),
    (0.55, 1.0),
    (0.6, 1.5),
];

fn assert_sides_follow_the_step(model: &str, source: &str, step: fn(f64) -> f64) {
    for (time, ratio) in POINTS {
        assert_eq!(10.0 * time - 4.5, ratio, "the ratio at {time} is exact");
        let odd = step(ratio).rem_euclid(2.0) == 1.0;
        assert_eq!(
            issued_side(model, source, time),
            odd,
            "{model}: at ratio {ratio} the step is {}",
            step(ratio)
        );
    }
}

#[test]
fn a_floor_root_takes_the_side_of_the_exact_floor() {
    assert_sides_follow_the_step(
        "FloorStep",
        "model FloorStep\n  Real y = floor(10 * time - 4.5);\nend FloorStep;",
        f64::floor,
    );
}

#[test]
fn an_integer_root_takes_the_side_of_the_exact_floor() {
    assert_sides_follow_the_step(
        "IntegerStep",
        "model IntegerStep\n  Integer k = integer(10 * time - 4.5);\nend IntegerStep;",
        f64::floor,
    );
}

/// Ceil switches just after each integer a rising ratio reaches, so its
/// parity, not floor's, gives the side.
#[test]
fn a_ceil_root_takes_the_side_of_the_exact_ceil() {
    assert_sides_follow_the_step(
        "CeilStep",
        "model CeilStep\n  Real y = ceil(10 * time - 4.5);\nend CeilStep;",
        f64::ceil,
    );
}

/// Trunc keeps 0 on both sides of zero: the sine changes sign there, the
/// issued root does not.
#[test]
fn a_div_root_takes_the_side_of_the_exact_trunc_and_has_no_switch_at_zero() {
    let source = "model DivStep\n  Real q = div(10 * time - 4.5, 1.0);\nend DivStep;";
    assert_sides_follow_the_step("DivStep", source, f64::trunc);
    let around_zero = [0.4, 0.45, 0.5].map(|time| issued_side("DivStep", source, time));
    assert_eq!(around_zero, [false; 3], "no switch at a ratio of zero");
}
