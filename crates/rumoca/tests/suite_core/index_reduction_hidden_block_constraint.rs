//! An algebraic loop that matching proves regular but whose rows are exactly
//! dependent in value: a floating star of an m >= 4 phase winding with a
//! zero-sequence inductor, where `m*i0 = sum(i)` and `sum(i) = 0` together
//! state `m*i0 = 0`, a constraint on a selected state that index reduction
//! never saw. Structural analysis proves the dependence exactly in the source,
//! places the constraint, and selects again, so each model simulates. With
//! m = 3 matching already sees it, with a grounded star there is none, and a
//! dependence that is not exact in the written literals is left as it is.

use super::index_reduction_linear_dependence::repaired_rows;
use rumoca::Compiler;
use rumoca_ir_dae as dae;
use rumoca_sim::{SimOptions, SimSolverMode, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
package HiddenStar
  model Floating "a floating m = 5 star: a fundamental-wave winding with a zero-sequence inductor"
    parameter Integer m = 5;
    parameter Real R = 0.5;
    parameter Real N = 1;
    parameter Real G = 0.01;
    parameter Real Lzero = 0.002;
    parameter Real V = 100;
    parameter Real w = 314.1592653589793;
    parameter Real th[m] = {(k - 1)*6.283185307179586/m for k in 1:m};
    Real i[m];
    Real vind[m];
    Real vstar;
    Real i0;
    Real v0;
    Real Phi_re(start = 0, fixed = true);
    Real Phi_im(start = 0, fixed = true);
  equation
    for k in 1:m loop
      V*(if k == 1 then 1.2 else 1)*sin(w*time - th[k]) - R*i[k] - vind[k] - v0 = vstar;
      vind[k] = N*(cos(th[k])*der(Phi_re) + sin(th[k])*der(Phi_im));
    end for;
    Phi_re = G*N*sum(cos(th[k])*i[k] for k in 1:m);
    Phi_im = G*N*sum(sin(th[k])*i[k] for k in 1:m);
    m*i0 = sum(i);
    v0 = Lzero*der(i0);
    sum(i) = 0 "floating star";
  end Floating;

  model Grounded "the star grounded: i0 is free and nothing is hidden"
    parameter Integer m = 5;
    parameter Real R = 0.5;
    parameter Real N = 1;
    parameter Real G = 0.01;
    parameter Real Lzero = 0.002;
    parameter Real V = 100;
    parameter Real w = 314.1592653589793;
    parameter Real th[m] = {(k - 1)*6.283185307179586/m for k in 1:m};
    Real i[m];
    Real vind[m];
    Real vstar;
    Real i0;
    Real v0;
    Real Phi_re(start = 0, fixed = true);
    Real Phi_im(start = 0, fixed = true);
  equation
    for k in 1:m loop
      V*(if k == 1 then 1.2 else 1)*sin(w*time - th[k]) - R*i[k] - vind[k] - v0 = vstar;
      vind[k] = N*(cos(th[k])*der(Phi_re) + sin(th[k])*der(Phi_im));
    end for;
    Phi_re = G*N*sum(cos(th[k])*i[k] for k in 1:m);
    Phi_im = G*N*sum(sin(th[k])*i[k] for k in 1:m);
    m*i0 = sum(i);
    v0 = Lzero*der(i0);
    vstar = 0 "grounded star";
  end Grounded;

  model ThreePhase "m = 3: four rows on three currents, so matching sees the constraint"
    extends Floating(m = 3);
  end ThreePhase;

  model Tunable "the zero-sequence coefficient is a tunable parameter: not exact"
    parameter Integer m = 5;
    parameter Real k0 = 1;
    parameter Real R = 0.5;
    parameter Real N = 1;
    parameter Real G = 0.01;
    parameter Real Lzero = 0.002;
    parameter Real V = 100;
    parameter Real w = 314.1592653589793;
    parameter Real th[m] = {(k - 1)*6.283185307179586/m for k in 1:m};
    Real i[m];
    Real vind[m];
    Real vstar;
    Real i0;
    Real v0;
    Real Phi_re(start = 0, fixed = true);
    Real Phi_im(start = 0, fixed = true);
  equation
    for k in 1:m loop
      V*(if k == 1 then 1.2 else 1)*sin(w*time - th[k]) - R*i[k] - vind[k] - v0 = vstar;
      vind[k] = N*(cos(th[k])*der(Phi_re) + sin(th[k])*der(Phi_im));
    end for;
    Phi_re = G*N*sum(cos(th[k])*i[k] for k in 1:m);
    Phi_im = G*N*sum(sin(th[k])*i[k] for k in 1:m);
    m*i0 = k0*sum(i);
    v0 = Lzero*der(i0);
    sum(i) = 0;
  end Tunable;

  model BesideLoopClosure "the floating star beside a pendulum, whose closure selects through the formal path"
    extends Floating;
    Real x(start = 1, fixed = true);
    Real y(start = 0);
    Real vx(start = 0, fixed = true);
    Real vy(start = 0);
    Real lambda;
  equation
    der(x) = vx;
    der(y) = vy;
    der(vx) = -lambda*x;
    der(vy) = -lambda*y - 9.81;
    x*x + y*y = 1;
  end BesideLoopClosure;

  model TwoStars "two floating stars in separate blocks: two repairs"
    Floating a;
    Floating b(V = 50);
  end TwoStars;

  model VectorRows "the two dependent rows as vector equations: structured elements only"
    parameter Integer m = 5;
    parameter Real R = 0.5;
    parameter Real N = 1;
    parameter Real G = 0.01;
    parameter Real Lzero = 0.002;
    parameter Real V = 100;
    parameter Real w = 314.1592653589793;
    parameter Real th[m] = {(k - 1)*6.283185307179586/m for k in 1:m};
    Real i[m];
    Real vind[m];
    Real vstar;
    Real i0;
    Real v0;
    Real Phi_re(start = 0, fixed = true);
    Real Phi_im(start = 0, fixed = true);
    Real z1;
    Real z2;
  equation
    for k in 1:m loop
      V*(if k == 1 then 1.2 else 1)*sin(w*time - th[k]) - R*i[k] - vind[k] - v0 = vstar;
      vind[k] = N*(cos(th[k])*der(Phi_re) + sin(th[k])*der(Phi_im));
    end for;
    Phi_re = G*N*sum(cos(th[k])*i[k] for k in 1:m);
    Phi_im = G*N*sum(sin(th[k])*i[k] for k in 1:m);
    {m*i0, z1} = {sum(i), 0};
    v0 = Lzero*der(i0);
    {sum(i), z2} = {0, 0} "floating star";
  end VectorRows;

  model ParametersOnly "two dependent loop rows whose combination reads parameters only: inconsistent, no state"
    parameter Real p = 1;
    parameter Real q = 3;
    Real x(start = 0, fixed = true);
    Real a;
    Real b;
  equation
    der(x) = a - x;
    a + b = p;
    2*a + 2*b = q;
  end ParametersOnly;

  connector Pin
    Real v;
    flow Real i;
  end Pin;

  model Phases "m sinusoidal sources between p and n, phase 1 unbalanced"
    parameter Integer m = 5;
    parameter Real V = 100;
    parameter Real w = 314.1592653589793;
    Pin p[m];
    Pin n[m];
  equation
    for k in 1:m loop
      p[k].v - n[k].v = V*(if k == 1 then 1.2 else 1)*sin(w*time - (k - 1)*6.283185307179586/m);
      p[k].i + n[k].i = 0;
    end for;
  end Phases;

  model Winding "a fundamental-wave winding with a zero-sequence inductor, from p to n"
    parameter Integer m = 5;
    parameter Real R = 0.5;
    parameter Real N = 1;
    parameter Real G = 0.01;
    parameter Real Lzero = 0.002;
    parameter Real th[m] = {(k - 1)*6.283185307179586/m for k in 1:m};
    Pin p[m];
    Pin n[m];
    Real i[m];
    Real vind[m];
    Real i0;
    Real v0;
    Real Phi_re(start = 0, fixed = true);
    Real Phi_im(start = 0, fixed = true);
  equation
    i = p.i;
    p.i + n.i = zeros(m);
    p.v - n.v = R*i + vind + fill(v0, m);
    for k in 1:m loop
      vind[k] = N*(cos(th[k])*der(Phi_re) + sin(th[k])*der(Phi_im));
    end for;
    Phi_re = G*N*sum(cos(th[k])*i[k] for k in 1:m);
    Phi_im = G*N*sum(sin(th[k])*i[k] for k in 1:m);
    m*i0 = sum(i);
    v0 = Lzero*der(i0);
  end Winding;

  model Star "joins m pins at one pin"
    parameter Integer m = 5;
    Pin plug[m];
    Pin pin_n;
  equation
    for k in 1:m loop
      connect(plug[k], pin_n);
    end for;
  end Star;

  model Ground
    Pin p;
  equation
    p.v = 0;
  end Ground;

  model Connected "Floating as connected components: the star's pin current is an earlier block's value"
    Phases source;
    Winding winding;
    Star sourceStar;
    Star windingStar;
    Ground ground;
  equation
    connect(source.p, winding.p);
    connect(source.n, sourceStar.plug);
    connect(sourceStar.pin_n, ground.p);
    connect(winding.n, windingStar.plug);
  end Connected;
end HiddenStar;
"#;

fn compile(model: &str) -> std::sync::Arc<dae::Dae> {
    Compiler::new()
        .model(model)
        .compile_str(SOURCE, "hidden_star.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"))
        .dae
}

fn options(solver_mode: SimSolverMode) -> SimOptions {
    SimOptions {
        t_end: 0.15,
        dt: Some(0.001),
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

/// `i0`, `v0` and the phase-current sum vanish, and the star sits at the mean
/// source voltage `0.2*V*sin(w*t)/5`, with `prefix` the winding's path.
fn assert_floating_star(result: &rumoca_sim::SimResult, label: &str, prefix: &str, star: &str) {
    for name in ["i0", "v0"] {
        for &value in column(result, &format!("{prefix}{name}")) {
            assert!(value.abs() <= 1e-9, "{label}: {prefix}{name} = {value}");
        }
    }
    for (step, _) in result.times.iter().enumerate() {
        let sum: f64 = (1..=5)
            .map(|k| column(result, &format!("{prefix}i[{k}]"))[step])
            .sum();
        assert!(sum.abs() <= 1e-9, "{label}: sum(i) = {sum}");
    }
    for (t, value) in result.times.iter().zip(column(result, star)) {
        let exact = 4.0 * (314.159_265_358_979_3 * t).sin();
        assert!(
            (value - exact).abs() <= 1e-6,
            "{label}: {star} at {t}: {value} vs {exact}"
        );
    }
}

/// Before the repair each stopped with an algebraic block singular in value.
#[test]
fn a_hidden_floating_star_constraint_is_placed() {
    for solver_mode in [SimSolverMode::Bdf, SimSolverMode::RkLike] {
        let result = simulate("HiddenStar.Floating", solver_mode);
        assert_floating_star(&result, &format!("Floating {solver_mode:?}"), "", "vstar");
    }
    assert_eq!(repaired_rows(&compile("HiddenStar.Floating")).len(), 1);
}

/// Connected components: the dependence runs through vector equations and
/// flow balances, and reads the star pin's current, an earlier block's value.
#[test]
fn a_hidden_constraint_through_connections_is_placed() {
    let result = simulate("HiddenStar.Connected", SimSolverMode::Bdf);
    for name in ["winding.i0", "winding.v0"] {
        for &value in column(&result, name) {
            assert!(value.abs() <= 1e-9, "{name} = {value}");
        }
    }
    let source = compile("HiddenStar.Connected");
    let replaced = repaired_rows(&source);
    assert_eq!(replaced.len(), 1);
    // A connection or flow-balance row is replaced before a written one (A6).
    let origins: Vec<dae::DaeProvenanceOrigin> = source.inspect(|view| {
        view.continuous_owners()
            .map(|owner| match owner {
                dae::ContinuousOwnerView::Residual { equation, .. } => equation.provenance(),
                dae::ContinuousOwnerView::Structured { family, .. } => family.provenance(),
            })
            .filter(|provenance| provenance.span() == replaced[0])
            .map(|provenance| provenance.origin())
            .collect()
    });
    assert!(
        !origins.is_empty()
            && origins.iter().all(|origin| matches!(
                origin,
                dae::DaeProvenanceOrigin::Generated(
                    dae::DaeGeneration::ConnectionEquation
                        | dae::DaeGeneration::FlowBalanceEquation
                )
            )),
        "the replaced row is a connection or flow-balance row: {origins:?}"
    );
}

/// The pendulum selects through the formal path, which the reducer's own
/// repair never sees: the selected system is repaired and selected again.
#[test]
fn a_selection_from_formal_derivatives_is_repaired() {
    let result = simulate("HiddenStar.BesideLoopClosure", SimSolverMode::Bdf);
    assert_floating_star(&result, "BesideLoopClosure", "", "vstar");
}

/// Two stars in separate blocks take exactly two repairs, and selection ends.
#[test]
fn two_hidden_constraints_take_two_repairs() {
    let result = simulate("HiddenStar.TwoStars", SimSolverMode::Bdf);
    assert_floating_star(&result, "TwoStars", "a.", "a.vstar");
    assert_eq!(repaired_rows(&compile("HiddenStar.TwoStars")).len(), 2);
}

/// A grounded star hides nothing, and with m = 3 matching sees the
/// constraint; both simulate as before.
#[test]
fn a_star_without_a_hidden_constraint_is_not_repaired() {
    assert_eq!(repaired_rows(&compile("HiddenStar.Grounded")), Vec::new());
    simulate("HiddenStar.Grounded", SimSolverMode::Bdf);
    let result = simulate("HiddenStar.ThreePhase", SimSolverMode::Bdf);
    for &value in column(&result, "i0") {
        assert!(value.abs() <= 1e-9, "ThreePhase: i0 = {value}");
    }
}

/// No tolerance: a dependence through a tunable coefficient is not exact, one
/// whose only nonzero rows are vector-equation elements has no scalar row to
/// replace, and one whose combination reads no state (parameters only) states
/// no constraint to place; each is left as it is, and the runtime still names
/// its block.
#[test]
fn a_dependence_that_cannot_be_placed_is_left() {
    for model in [
        "HiddenStar.Tunable",
        "HiddenStar.VectorRows",
        "HiddenStar.ParametersOnly",
    ] {
        assert_eq!(repaired_rows(&compile(model)), Vec::new(), "{model}");
        assert!(
            simulate_dae_with_diagnostics(&compile(model), &options(SimSolverMode::Bdf)).is_err(),
            "{model} is not repaired, so its singular block is still refused"
        );
    }
}
