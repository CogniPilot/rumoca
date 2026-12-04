//! Verify that only a proved unique clipped affine root replaces the torn solve.
use rumoca::Compiler;
use rumoca_sim::{SimOptions, lower_dae_for_simulation, simulate_dae_with_diagnostics};

const MODEL: &str = "
model Bounded
  Real u(start=-0.4, fixed=true);
  parameter Real gain(min=0)=0.7;
  parameter Real scale(min=1e-12)=2;
  Real x;
  Real first;
  Real second;
equation
  der(u) = 1 - 0.02*x;
  first = u*x + 0.3;
  second = 0.25*x - 2*u;
  x = max(0, 1-3*time-gain*(u*first/scale+second));
end Bounded;";

fn has_torn_solve(source: &str) -> bool {
    let compiled = Compiler::new()
        .model("Bounded")
        .compile_str(source, "Bounded.mo")
        .unwrap();
    let solve = lower_dae_for_simulation(&compiled.dae, &SimOptions::default()).unwrap();
    solve
        .problem
        .continuous
        .algebraic_projection_plan
        .blocks
        .explicit_blocks()
        .any(|b| b.tearing.is_some())
}

#[test]
fn declaration_bounds_certify_feedback_across_both_branches() {
    assert!(!has_torn_solve(MODEL));
    let compiled = Compiler::new()
        .model("Bounded")
        .compile_str(MODEL, "Bounded.mo")
        .unwrap();
    let trajectory = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 2.0,
            dt: Some(0.05),
            ..Default::default()
        },
    )
    .unwrap();
    let column = |name| &trajectory.data[trajectory.names.iter().position(|n| n == name).unwrap()];
    let x = column("x");
    assert!(x[0] > 0.0 && *x.last().unwrap() == 0.0);
    for (i, &t) in trajectory.times.iter().enumerate() {
        let u = column("u")[i];
        let first = column("first")[i];
        let second = column("second")[i];
        assert!((first - (u * x[i] + 0.3)).abs() < 1e-7);
        assert!((second - (0.25 * x[i] - 2.0 * u)).abs() < 1e-7);
        let rhs = (1.0 - 3.0 * t - 0.7 * (u * first / 2.0 + second)).max(0.0);
        assert!((x[i] - rhs).abs() < 1e-7, "original residual at {t}");
    }
}

#[test]
fn insufficient_bounds_and_nonlinear_feedback_keep_the_original_solve() {
    for source in [
        MODEL.replace("gain(min=0)", "gain"),
        MODEL.replace("scale(min=1e-12)", "scale(min=0)"),
        MODEL.replace("first = u*x", "first = x*x"),
        MODEL.replace("gain*(u*first/scale+second)", "gain*(first/scale+second)"),
    ] {
        assert!(has_torn_solve(&source), "{source}");
    }
}
