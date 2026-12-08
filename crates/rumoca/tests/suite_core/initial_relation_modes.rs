//! An algebraic loop whose initialization solution lies across a relation
//! from its start values (SPEC_0022 EQN-041).
//!
//! `CheckValve` is the check valve of `Modelica.Fluid.Machines.PartialPump`
//! (`checkValve = true`) between two fixed pressures, with the pump curve
//! `30 - 50*V - 500*V^2`: the flow coordinate `s` starts at zero, on the closed
//! side, and the head `H` decides the side of the solution. A Newton step from
//! the closed side that ends on the open one finds a residual no smaller than
//! the one it left, so the literal refresh alone accepts no step.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

const SOURCE: &str = "
package RelationModes
  model CheckValve
    parameter Real H = 10;
    Real s(start = 0);
    Real V;
    Real head;
  equation
    head = if s > 0 then 30 - 50*V - 500*V^2 else 30 - s;
    V = if s > 0 then s/1000 else 0;
    head = H;
  end CheckValve;
  model Closed
    extends CheckValve(H = 40);
  end Closed;
  model NoMode \"Each side of the relation contradicts itself\"
    Real x(start = 0);
    Real y;
  equation
    y = if x > 0 then -1 else 1;
    x = y;
  end NoMode;
end RelationModes;";

fn simulate(model: &str) -> Result<SimResult, String> {
    let dae = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "initial_relation_modes.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"))
        .dae;
    rumoca_sim::reset_projection_fallbacks();
    simulate_dae_with_diagnostics(
        &dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.5),
            ..Default::default()
        },
    )
    .map_err(|error| format!("{error:?}"))
}

fn initial(result: &SimResult, name: &str) -> f64 {
    let index = result.names.iter().position(|n| n == name).unwrap();
    result.data[index][0]
}

#[test]
fn a_check_valve_seeded_closed_initializes_open() {
    let result = simulate("RelationModes.CheckValve").unwrap();
    // 30 - 50*V - 500*V^2 = 10 on the open side.
    let v = (-50.0 + 42_500.0_f64.sqrt()) / 1000.0;
    let (s, flow) = (initial(&result, "s"), initial(&result, "V"));
    assert!((flow - v).abs() < 1e-9, "V = {flow}");
    assert!((s - 1000.0 * v).abs() < 1e-6, "s = {s}");
    assert!(
        rumoca_sim::projection_fallbacks().initial_relation_modes > 0,
        "the solution is reached through the relation modes"
    );
}

#[test]
fn a_check_valve_that_stays_closed_needs_no_mode_iteration() {
    let result = simulate("RelationModes.Closed").unwrap();
    assert_eq!(initial(&result, "V"), 0.0);
    assert!((initial(&result, "s") + 10.0).abs() < 1e-9);
    assert_eq!(rumoca_sim::projection_fallbacks().initial_relation_modes, 0);
}

#[test]
fn a_system_without_a_consistent_mode_reports_its_literal_failure() {
    let error = simulate("RelationModes.NoMode").unwrap_err();
    assert!(error.contains("algebraic projection"), "{error}");
    assert_eq!(rumoca_sim::projection_fallbacks().initial_relation_modes, 0);
}
