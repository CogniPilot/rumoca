//! MLS 3.7 §8.6: initialization solves every equation at once, so whether it
//! converges cannot depend on the order the components are declared in. The
//! initialization fixed point re-evaluates the relation memory on the
//! projected geometry; when that refresh solved again the algebraics the
//! projection had just settled, by a separately torn plan, it returned them
//! only to that plan's own accuracy, and the fixed point never came to rest
//! for some declaration orders of an MSL tank with two emptying pipes.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

/// The tank example `Modelica.Fluid.Examples.AST_BatchPlant.Test
/// .TankWithEmptyingPipe2`, its five components declared in `order`.
#[cfg(feature = "msl-sim-tests")]
fn tank_in_order(order: [&str; 5]) -> String {
    let declaration = |name: &str| match name {
        "ambient_fixed" => {
            "  Modelica.Fluid.Sources.Boundary_pT ambient_fixed(nPorts=1, redeclare package Medium = W, p=system.p_ambient, T=system.T_ambient);"
        }
        "tank1" => {
            "  Modelica.Fluid.Examples.AST_BatchPlant.BaseClasses.TankWithTopPorts tank1(redeclare package Medium = W, crossArea=1, V0=0.1, height=2, nPorts=2, portsData={Modelica.Fluid.Vessels.BaseClasses.VesselPortsData(diameter=0.05, height=0), Modelica.Fluid.Vessels.BaseClasses.VesselPortsData(diameter=0.1, height=1)}, level_start=2, stiffCharacteristicForEmptyPort=true);"
        }
        "pipe1" => {
            "  Modelica.Fluid.Pipes.StaticPipe pipe1(redeclare package Medium = W, length=1, diameter=0.1, height_ab=1);"
        }
        "pipe2" => {
            "  Modelica.Fluid.Pipes.StaticPipe pipe2(redeclare package Medium = W, length=1, diameter=0.1, height_ab=1);"
        }
        "ambient_fixed1" => {
            "  Modelica.Fluid.Sources.Boundary_pT ambient_fixed1(nPorts=1, redeclare package Medium = W, p=system.p_ambient, T=system.T_ambient);"
        }
        other => panic!("no component {other}"),
    };
    let components: Vec<&str> = order.iter().map(|name| declaration(name)).collect();
    format!(
        "model Tank
  package W = Modelica.Media.Water.ConstantPropertyLiquidWater;
  inner Modelica.Fluid.System system(energyDynamics=Modelica.Fluid.Types.Dynamics.FixedInitial, massDynamics=Modelica.Fluid.Types.Dynamics.FixedInitial);
{}
equation
  connect(tank1.ports[1], pipe1.port_b);
  connect(ambient_fixed.ports[1], pipe1.port_a);
  connect(tank1.ports[2], pipe2.port_b);
  connect(ambient_fixed1.ports[1], pipe2.port_a);
end Tank;
",
        components.join("\n")
    )
}

/// Two declaration orders whose initialization did not converge (each declares
/// `pipe2` before its boundary `ambient_fixed1`): the example's own, and one
/// that starts with the pipe.
#[cfg(feature = "msl-sim-tests")]
const ORDERS: [[&str; 5]; 2] = [
    ["ambient_fixed", "tank1", "pipe1", "pipe2", "ambient_fixed1"],
    ["pipe2", "ambient_fixed1", "ambient_fixed", "tank1", "pipe1"],
];

/// Needs the MSL on disk, so it is built only where the MSL tests are: a run
/// without them does not have the fixture, and with them it is required.
#[cfg(feature = "msl-sim-tests")]
#[test]
fn initialization_converges_whatever_order_the_components_are_declared_in() {
    let root = super::native_linear_solve::msl_root().expect("the required MSL fixture exists");
    for order in ORDERS {
        let compiled = Compiler::new()
            .model("Tank")
            .source_root(root.to_string_lossy().as_ref())
            .compile_str_dae(&tank_in_order(order), "Tank.mo")
            .unwrap_or_else(|error| panic!("{order:?} compiles: {error}"));
        let result = simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end: 1.0,
                dt: Some(0.5),
                ..SimOptions::default()
            },
        )
        .unwrap_or_else(|error| panic!("{order:?} initializes and simulates: {error}"));
        let level = result
            .names
            .iter()
            .position(|name| name == "tank1.level")
            .expect("the tank level is recorded");
        assert!(
            result.data[level].iter().all(|value| value.is_finite()),
            "{order:?}: tank1.level stays finite"
        );
    }
}

/// A correctness row for the remainder path. The homotopy makes the
/// initialization projection settle the algebraics itself, so the relation
/// memory is refreshed through the root refresh's certified remainder. `x`
/// initializes from 0 to 1 and `y` lies in the branch `x > 0.5` selects, so
/// `y = 2` at t = 0 (OpenModelica: `y = 2`). It does not guard the outer
/// re-projection after a memory change: the projection's own discrete
/// iteration settles this relation before the outer loop reads it.
#[test]
fn an_algebraic_in_a_relation_branch_settles_on_the_remainder_path() {
    const FLIP: &str = "
model Flip
  Real x(start = 0, fixed = false);
  Real y(start = 0.2);
initial equation
  x = 1;
equation
  der(x) = -0.1;
  0 = homotopy(actual = y^3 + y - (if x > 0.5 then 10 else 2), simplified = y - 1);
end Flip;
";
    let compiled = Compiler::new()
        .model("Flip")
        .compile_str_dae(FLIP, "Flip.mo")
        .unwrap_or_else(|error| panic!("Flip compiles: {error}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.1,
            dt: Some(0.1),
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("Flip simulates: {error}"));
    let y = result
        .names
        .iter()
        .position(|name| name == "y")
        .expect("y is recorded");
    let y0 = result.data[y][0];
    assert!((y0 - 2.0).abs() < 1e-9, "y at t = 0 is {y0}, not 2");
}
