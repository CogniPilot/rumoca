//! Regression: scalar `der(p[i]) = v[i]` rows of an array ODE must each match
//! 1:1 with their own `der` unknown, not collapse into a coupled SCC.
//!
//! Before the fix, the structural incidence collected the *un-subscripted* base
//! name of a `der(...)` operand (`der(p[1])` -> `p`). The array fallback in the
//! unknown resolver then expanded `p` to every `der(p[i])`, so each of the three
//! trivially explicit `der(p[i]) = v[i]` rows was marked incident to all three
//! `der(p)` unknowns. Matching grouped them into a spurious 3x3 coupled SCC,
//! and tearing turned that block into a structurally singular linear system
//! (`SymbolicSingular`) — even though the equations are a plain explicit ODE.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, eval_dae_at, structural_report_for_dae};

// A 9-state explicit ODE whose `der` depends on a matrix-valued function output
// fed through a matrix product (`der(s) = M*s`, `M = mat9(s)`). This is the
// minimal shape of the kinematic-quadrotor chain that exposed the bug.
const ARRAY_DER_MODEL: &str = r#"
within;
function helper
  input Real a; input Real b; output Real c;
algorithm
  c := a * b + sin(a) - cos(b);
end helper;
function mat9
  input Real x[9]; output Real M[9,9];
algorithm
  for i in 1:9 loop
    for j in 1:9 loop
      M[i,j] := helper(x[i], x[j]) + (if i == j then 1.0 else 0.0);
    end for;
  end for;
end mat9;
model ArrayDer
  Real s[9](each start = 0.1, each fixed = true);
  Real M[9,9];
  Real y[9];
equation
  M = mat9(s);
  y = M * s;
  der(s) = y;
end ArrayDer;
"#;

#[test]
fn array_der_rows_do_not_form_spurious_coupled_scc() {
    let compiled = Compiler::new()
        .model("ArrayDer")
        .compile_str(ARRAY_DER_MODEL, "ArrayDer.mo")
        .expect("compile to DAE should succeed");

    let report = structural_report_for_dae(&compiled.dae, &SimOptions::default())
        .expect("structural analysis should succeed");

    // The explicit ODE has no algebraic loop: every block must be scalar.
    assert_eq!(
        report.coupled_block_count(),
        0,
        "der(s[i]) = y[i] must not be grouped into a coupled SCC; largest coupled block = {}",
        report.largest_coupled_block()
    );

    // And it must actually evaluate to a finite, correct derivative.
    let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .expect("explicit ODE should lower and evaluate");
    assert!(
        probe.report.error.is_none(),
        "eval error: {:?}",
        probe.report.error
    );
    assert!(
        probe.report.nonfinite().next().is_none(),
        "derivatives must be finite"
    );
}

const ORDERED_FLUX_FAMILIES: &str = r#"
model SplitFlux
  Real x[4](each start=1, each fixed=true);
  Real f[4];
equation
  for i in 1:4 loop
    der(x[i]) = -f[i];
  end for;
  f[1] = x[1]^2;
  for i in 2:4 loop
    f[i] = x[i]^2;
  end for;
end SplitFlux;

model ShiftedFlux
  Real x[4](each start=1, each fixed=true);
  Real a[4];
  Real b[4];
equation
  a[1] = x[1]^2;
  for i in 1:3 loop
    a[i+1] = b[i] + x[i+1]^2;
  end for;
  for i in 1:4 loop
    b[i] = 0.25*a[i]^2;
  end for;
  for i in 1:4 loop
    der(x[i]) = -b[i];
  end for;
end ShiftedFlux;

model CoupledFlux
  Real x[4](each start=1, each fixed=true);
  Real a[4];
  Real b[4];
equation
  for i in 1:4 loop
    a[i] = 0.5*b[i] + x[i]^2;
  end for;
  for i in 1:4 loop
    b[i] = 0.25*a[i];
  end for;
  for i in 1:4 loop
    der(x[i]) = -b[i];
  end for;
end CoupledFlux;
"#;

#[test]
fn matched_flux_families_follow_checked_dependencies() {
    for (model, coupled, expected_derivatives) in [
        ("SplitFlux", 0, vec![-1.0; 4]),
        (
            "ShiftedFlux",
            0,
            (0..4)
                .scan(0.0_f64, |previous, _| {
                    *previous = 0.25 * (1.0 + *previous).powi(2);
                    Some(-*previous)
                })
                .collect(),
        ),
        ("CoupledFlux", 4, vec![-2.0 / 7.0; 4]),
    ] {
        let compiled = Compiler::new()
            .model(model)
            .compile_str(ORDERED_FLUX_FAMILIES, "OrderedFluxFamilies.mo")
            .unwrap();
        let options = SimOptions::default();
        let structure = structural_report_for_dae(&compiled.dae, &options).unwrap();
        assert_eq!(structure.coupled_block_count(), coupled, "{model}");
        let derivative_family = structure.blocks.last().unwrap();
        assert_eq!(derivative_family.size(), 4, "{model}: {structure}");
        assert!(!derivative_family.is_coupled(), "{model}: {structure}");
        if model == "SplitFlux" {
            assert_eq!(structure.blocks.len(), 3, "{structure}");
        }

        let probe = eval_dae_at(&compiled.dae, &options, &[], 0.0).unwrap();
        assert!(
            probe.report.error.is_none(),
            "{model}: {:?}",
            probe.report.error
        );
        assert_eq!(
            probe.report.derivatives.len(),
            expected_derivatives.len(),
            "{model}"
        );
        for (actual, expected) in probe.report.derivatives.iter().zip(expected_derivatives) {
            assert!(
                (actual.value - expected).abs() < 1e-8,
                "{model}: {actual:?} vs {expected}"
            );
        }
    }
}
