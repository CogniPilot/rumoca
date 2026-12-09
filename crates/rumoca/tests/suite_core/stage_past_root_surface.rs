//! An explicit step whose stages lie past a root surface while its end does
//! not.
//!
//! A level rises at 8 mm/s to an overflow's edge at 0.15 m. Past the edge,
//! while `regular` is still held false, the port's other branch drains the
//! tank hard (a time constant of 1.6 ms, as a vessel's port above its level
//! does); once the event has switched `regular` on, the overflow carries the
//! feed 1.3 mm over the edge. An explicit Runge-Kutta step over the edge
//! evaluated its later stages in that drain, came back below the edge within
//! the step, and its error estimate passed it: neither end of the step showed
//! the crossing the root scan looks for, the event was missed, and the level
//! sawed below the edge (the level rig of fabelica's examples, issue 20).

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, SimSolverMode, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
model OverflowEdge
  parameter Real A = 6.875e-4 "cross area";
  parameter Real q = 0.0055 "feed";
  parameter Real H = 0.15 "the overflow's edge";
  parameter Real k = 425 "past the edge, the held branch drains this per metre";
  parameter Real c = 4.2 "the overflow's flow per metre over the edge";
  Real L(start = 0.10, fixed = true);
  Boolean regular = L >= H;
  Real out = if regular then c*(L - H) else k*max(0, L - H);
equation
  1000*A*der(L) = q - out;
  annotation(experiment(StopTime = 10, Interval = 0.05));
end OverflowEdge;
"#;

fn simulate(tolerance: f64) -> SimResult {
    let compiled = Compiler::new()
        .model("OverflowEdge")
        .compile_str(SOURCE, "OverflowEdge.mo")
        .unwrap_or_else(|error| panic!("OverflowEdge compiles: {error:?}"));
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 8.0,
            dt: Some(0.05),
            rtol: tolerance,
            atol: tolerance,
            solver_mode: SimSolverMode::RkLike,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("OverflowEdge simulates: {error}"))
}

fn at(result: &SimResult, name: &str, time: f64) -> f64 {
    let column = result
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("{name} is recorded"));
    let row = result
        .times
        .iter()
        .position(|t| (t - time).abs() < 1e-9)
        .unwrap_or_else(|| panic!("a sample at {time}"));
    result.data[column][row]
}

/// The edge is reached at 6.25 s; from there the level approaches 0.15131 m
/// with a time constant of 0.164 s. Before the fix the step over the edge was
/// accepted with its stages in the drain: at 1e-3 the level stayed below the
/// edge for the whole run, at 1e-4 the event came 0.2 s late after a dip.
#[test]
fn a_step_whose_stages_lie_past_the_edge_finds_the_crossing() {
    for tolerance in [1e-3, 1e-4] {
        let result = simulate(tolerance);
        assert_eq!(at(&result, "regular", 6.3), 1.0, "rtol {tolerance}");
        for (time, exact) in [(6.3, 0.150345), (6.5, 0.151025)] {
            let level = at(&result, "L", time);
            assert!(
                (level - exact).abs() < 1e-4,
                "rtol {tolerance}: L({time}) = {level}, exactly {exact}"
            );
        }
    }
}
