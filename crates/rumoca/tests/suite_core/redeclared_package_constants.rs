//! A component that redeclares a replaceable package reads that package's
//! constants and never its declaration's default (MLS 3.7 §7.3): the
//! redeclared element replaces the declaration in that instance.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, simulate_dae};

/// `Net` declares `Medium = One`, a pure substance (`fixedX`, so `nXi = 0`);
/// the component redeclares `Two`, a mixture of two (`nXi = 1`), as
/// Modelica.Media's ConstantPropertyLiquidWater and MoistAir are. `Two` does
/// not set `fixedX` itself: its `false` is `Base`'s default. The equation's
/// slice `1:Medium.nXi` reads the redeclared `nXi`.
const A_MIXTURE_REDECLARED_OVER_A_PURE_SUBSTANCE: &str = r#"
model RedeclaredMixture
  partial package Base
    constant String substanceNames[:] = {"single"};
    constant Boolean reducedX = true;
    constant Boolean fixedX = false;
    final constant Integer nS = size(substanceNames, 1);
    constant Integer nX = nS;
    final constant Integer nXi = if fixedX then 0 else if reducedX then nS - 1 else nS;
    constant Real reference_X[nX] = fill(1/nX, nX);
    constant Real X_default[nX] = reference_X;
  end Base;
  partial package PureSubstance
    extends Base(final reducedX = true, final fixedX = true);
  end PureSubstance;
  package One
    extends PureSubstance(substanceNames = {"water"});
  end One;
  package Two
    extends Base(substanceNames = {"water", "air"}, final reducedX = true, reference_X = {0.01, 0.99});
  end Two;
  connector Port
    replaceable package Medium = Base;
    Real Xi[Medium.nXi];
  end Port;
  model Net
    replaceable package Medium = One constrainedby Base;
    Port A(redeclare package Medium = Medium);
  equation
    A.Xi = Medium.X_default[1:Medium.nXi];
  end Net;
  Net net(redeclare package Medium = Two);
end RedeclaredMixture;
"#;

fn simulate(source: &str, model: &str) -> SimResult {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    simulate_dae(&compiled.dae, &SimOptions::default())
        .unwrap_or_else(|error| panic!("{model} simulates: {error:?}"))
}

/// One fraction, the mixture's first: the slice is `1:1`, not the empty `1:0`
/// of the declared pure substance, which left `net.A.Xi` without an equation
/// (ED001, 0 equations for 1 unknown).
#[test]
fn a_redeclared_package_s_constants_replace_its_declaration_s() {
    let simulation = simulate(
        A_MIXTURE_REDECLARED_OVER_A_PURE_SUBSTANCE,
        "RedeclaredMixture",
    );
    let column = simulation
        .names
        .iter()
        .position(|name| name == "net.A.Xi[1]")
        .unwrap_or_else(|| panic!("net.A.Xi[1] is recorded: {:?}", simulation.names));
    assert_eq!(simulation.data[column].last().copied(), Some(0.01));
}
