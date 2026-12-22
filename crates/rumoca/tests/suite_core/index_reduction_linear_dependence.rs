//! A state constraint whose derivative, with the derivative definitions
//! substituted, cancels the unknown matching pairs it with: the block is
//! regular by structure and singular in value, and the model's index is one
//! higher than structural analysis found. Structural analysis proves the
//! cancellation exactly and hands index reduction the constraint it states
//! (the LC conversion), so the model simulates with any solver. A cancellation
//! that is not exact in the written literals is left as it is, and the runtime
//! names the singular block.

use rumoca::Compiler;
use rumoca_ir_dae as dae;
use rumoca_sim::{SimOptions, SimSolverMode, simulate_dae_with_diagnostics};

/// `der(a) + der(b) = 0` with the definitions substituted leaves `b = 0` in
/// every model but `Tunable` and `Rounded`, so `f = 0` and `a = 1` throughout.
const SOURCE: &str = r#"
package Dependence
  model Pair
    Real a(start = 1, fixed = true);
    Real b;
    Real f;
  equation
    der(a) = f;
    der(b) = -f - b;
    a + b = 1;
  end Pair;

  model Decimal "cancels in the written decimals: 0.1 is 1/10"
    Real a(start = 1, fixed = true);
    Real b;
    Real f;
  equation
    der(a) = 0.1*f;
    der(b) = -0.1*f - b;
    a + b = 1;
  end Decimal;

  model Thirds "cancels through exact division"
    Real a(start = 1, fixed = true);
    Real b;
    Real f;
  equation
    der(a) = f/3;
    der(b) = -f/3 - b;
    2*a + 2*b = 2;
  end Thirds;

  model Rounded "a rounded third against an exact one: no exact cancellation"
    Real a(start = 1, fixed = true);
    Real b;
    Real f;
  equation
    der(a) = 0.3333333333333333*f;
    der(b) = -f/3 - b;
    a + b = 1;
  end Rounded;

  model Tunable "the coefficient is a tunable parameter: not exact"
    parameter Real k = 1;
    Real a(start = 1, fixed = true);
    Real b;
    Real f;
  equation
    der(a) = k*f;
    der(b) = -k*f - b;
    a + b = 1;
  end Tunable;

  model Star "a regular star point: vn is determined, nothing cancels"
    parameter Real L = 0.5;
    Real i1(start = 1, fixed = true);
    Real i2(start = -0.25, fixed = true);
    Real i3;
    Real vn;
  equation
    L*der(i1) = 1 - vn - i1;
    L*der(i2) = 2 - vn - i2;
    L*der(i3) = 3 - vn - i3;
    i1 + i2 + i3 = 0;
  end Star;
end Dependence;
"#;

fn compile(model: &str) -> std::sync::Arc<dae::Dae> {
    Compiler::new()
        .model(model)
        .compile_str(SOURCE, "linear_dependence.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"))
        .dae
}

fn options(solver_mode: SimSolverMode) -> SimOptions {
    SimOptions {
        t_end: 2.0,
        dt: Some(0.1),
        solver_mode,
        ..SimOptions::default()
    }
}

fn simulate(model: &str, solver_mode: SimSolverMode) -> rumoca_sim::SimResult {
    simulate_dae_with_diagnostics(&compile(model), &options(solver_mode))
        .unwrap_or_else(|error| panic!("{model} simulates with {solver_mode:?}: {error}"))
}

fn column<'a>(result: &'a rumoca_sim::SimResult, name: &str) -> &'a [f64] {
    let index = result
        .names
        .iter()
        .position(|n| n == name)
        .unwrap_or_else(|| panic!("no column {name}"));
    &result.data[index]
}

fn assert_constant(result: &rumoca_sim::SimResult, label: &str, name: &str, exact: f64) {
    for &value in column(result, name) {
        assert!(
            (value - exact).abs() <= 1e-6,
            "{label}: {name} = {value}, exact {exact}"
        );
    }
}

/// Before the repair BDF stopped with a singular projection block in each.
#[test]
fn an_exactly_cancelled_constraint_derivative_is_repaired() {
    for model in ["Dependence.Pair", "Dependence.Decimal", "Dependence.Thirds"] {
        for solver_mode in [SimSolverMode::Bdf, SimSolverMode::RkLike] {
            let result = simulate(model, solver_mode);
            let label = format!("{model} {solver_mode:?}");
            assert_constant(&result, &label, "a", 1.0);
            assert_constant(&result, &label, "b", 0.0);
            assert_constant(&result, &label, "f", 0.0);
        }
    }
}

/// No tolerance: a cancellation the written literals do not make exact, and
/// one through a tunable parameter, are left as they are. With `k = 1` the
/// tunable one is singular in value, so BDF refuses it as before.
#[test]
fn a_cancellation_that_is_not_exact_is_left() {
    for model in ["Dependence.Rounded", "Dependence.Tunable"] {
        assert_eq!(repaired_rows(&compile(model)), Vec::new(), "{model}");
    }
    assert!(
        simulate_dae_with_diagnostics(&compile("Dependence.Tunable"), &options(SimSolverMode::Bdf))
            .is_err(),
        "the tunable twin is not repaired, so BDF still refuses it"
    );
}

/// i3 = -i1 - i2 and, summing the three rows, vn = 2 exactly; each current
/// relaxes to its own source minus 2 at rate 1/L.
#[test]
fn a_regular_star_point_is_not_repaired() {
    let result = simulate("Dependence.Star", SimSolverMode::Bdf);
    assert_constant(&result, "Star", "vn", 2.0);
    let time = &result.times;
    for (k, (initial, target)) in [(1.0, -1.0), (-0.25, 0.0)].into_iter().enumerate() {
        let current = column(&result, ["i1", "i2"][k]);
        for (t, value) in time.iter().zip(current) {
            let exact = target + (initial - target) * (-t / 0.5_f64).exp();
            assert!(
                (value - exact).abs() <= 1e-4,
                "i{} at {t}: {value} vs {exact}",
                k + 1
            );
        }
    }
    assert_eq!(repaired_rows(&compile("Dependence.Star")), Vec::new());
}

/// The repair hands index reduction the lower-order constraint as a row it
/// made, at the span of the source definition it replaces; reduction keeps it
/// on the state manifold beside the source constraint.
#[test]
fn the_repaired_row_carries_index_reduction_provenance() {
    let source = compile("Dependence.Pair");
    let definitions: Vec<rumoca_core::Span> = source.inspect(|view| {
        view.continuous_owners()
            .take(2)
            .map(|owner| match owner {
                dae::ContinuousOwnerView::Residual { equation, .. } => equation.provenance().span(),
                dae::ContinuousOwnerView::Structured { .. } => panic!("scalar rows"),
            })
            .collect()
    });
    let repaired = repaired_rows(&source);
    assert_eq!(repaired.len(), 1, "{repaired:?}");
    assert!(
        definitions.contains(&repaired[0]),
        "{repaired:?} {definitions:?}"
    );
}

/// The spans of the manifold constraints index reduction made at a source
/// row that is not a constraint of the source: rows the repair replaced.
pub(super) fn repaired_rows(source: &dae::Dae) -> Vec<rumoca_core::Span> {
    let constraints: Vec<rumoca_core::Span> = source.inspect(|view| {
        view.continuous_owners()
            .filter_map(|owner| match owner {
                dae::ContinuousOwnerView::Residual { equation, .. } => {
                    let mut reads_derivative = false;
                    dae::for_each_expression(view, equation.residual(), |_, node| {
                        reads_derivative |= matches!(
                            node.operation(),
                            dae::ExpressionOperation::Coordinate(
                                dae::CoordinateView::Derivative(_)
                                    | dae::CoordinateView::Algebraic(_)
                            )
                        );
                    });
                    (!reads_derivative).then(|| equation.provenance().span())
                }
                dae::ContinuousOwnerView::Structured { .. } => None,
            })
            .collect()
    });
    let prepared = rumoca_phase_structural::prepare_for_solve(source).unwrap();
    prepared.inspect(|system| {
        system
            .manifold
            .iter()
            .filter_map(|residual| system.view.expression(*residual))
            .map(|node| node.provenance())
            .filter(|provenance| {
                provenance.origin()
                    == dae::DaeProvenanceOrigin::Generated(dae::DaeGeneration::IndexReduction)
                    && !constraints.contains(&provenance.span())
            })
            .map(|provenance| provenance.span())
            .collect()
    })
}
