//! Modelica names are case-sensitive (MLS 3.7 §2.3). A class that declares
//! both `N` and `n` has two parameters, and a reference to one never reads
//! the other, whichever of them a modifier sets.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, simulate_dae};

/// `B` sizes `x` and ranges its for-equation by the Integer `N`, and adds the
/// Real `n`. The component modifier sets only `n`.
const AN_UPPER_CASE_NAME_BESIDE_ITS_LOWER_CASE_TWIN: &str = r#"
model UpperRead
  model B
    parameter Integer N = 4;
    parameter Real n = 0;
    Real x[N];
  equation
    for i in 1:N loop
      x[i] = n + i;
    end for;
  end B;
  B b(n = 1);
  Real y = sum(b.x);
end UpperRead;
"#;

/// The mirror: `B` sizes and ranges by the Integer `n`, and adds the Real
/// `N`. The component modifier sets only `N`.
const A_LOWER_CASE_NAME_BESIDE_ITS_UPPER_CASE_TWIN: &str = r#"
model LowerRead
  model B
    parameter Integer n = 4;
    parameter Real N = 0;
    Real x[n];
  equation
    for i in 1:n loop
      x[i] = N + i;
    end for;
  end B;
  B b(N = 1);
  Real y = sum(b.x);
end LowerRead;
"#;

fn simulate(source: &str, model: &str) -> SimResult {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    simulate_dae(&compiled.dae, &SimOptions::default())
        .unwrap_or_else(|error| panic!("{model} simulates: {error:?}"))
}

fn last(simulation: &SimResult, name: &str) -> f64 {
    let column = simulation
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("{name} is recorded"));
    *simulation.data[column]
        .last()
        .unwrap_or_else(|| panic!("{name} has samples"))
}

/// Four elements, `{2, 3, 4, 5}`: the range reads `N = 4`, not the `n = 1`
/// the modifier set.
#[test]
fn a_modifier_of_the_lower_case_name_does_not_set_the_upper_case_one() {
    let simulation = simulate(AN_UPPER_CASE_NAME_BESIDE_ITS_LOWER_CASE_TWIN, "UpperRead");
    assert_eq!(last(&simulation, "b.x[4]"), 5.0);
    assert_eq!(last(&simulation, "y"), 14.0);
}

/// The same with the cases exchanged: the range reads `n = 4`, not the
/// `N = 1` the modifier set. This direction was already right; the row holds
/// it while the lookup changes.
#[test]
fn a_modifier_of_the_upper_case_name_does_not_set_the_lower_case_one() {
    let simulation = simulate(A_LOWER_CASE_NAME_BESIDE_ITS_UPPER_CASE_TWIN, "LowerRead");
    assert_eq!(last(&simulation, "b.x[4]"), 5.0);
    assert_eq!(last(&simulation, "y"), 14.0);
}
