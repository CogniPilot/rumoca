//! SPEC_0044 ME-EVENT-006: RobotR3's axis stops at t = 1.0934 while its gear
//! friction slides backward. The start conditions that come alive with
//! pre(mode) = Stuck are judged after the discrete settle under that `pre`,
//! where sa is the locked friction torque, so the element sticks instead of
//! cycling between the two sliding branches.

use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

use super::msl_sim_regression::require_msl_compiler;

#[test]
fn robot_r3_one_axis_sticks_when_its_gear_stops() {
    let compiled = require_msl_compiler()
        .model("OneAxisFrictionStop")
        .compile_str(
            "model OneAxisFrictionStop\n  extends Modelica.Mechanics.MultiBody.Examples.Systems.RobotR3.OneAxis;\nend OneAxisFrictionStop;\n",
            "OneAxisFrictionStop.mo",
        )
        .expect("the unchanged MSL RobotR3 axis should compile");
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.6,
            max_wall_seconds: Some(120.0),
            ..SimOptions::default()
        },
    )
    .expect("the axis runs through its friction stop at t = 1.0934");
    // PathPlanning1 terminates the run once the path and its swing time are
    // over (t = 1.4981), well after the friction stop.
    let termination = result
        .termination
        .as_ref()
        .unwrap_or_else(|| panic!("the path planner ends the run: {:?}", result.diagnostics));
    assert!(
        termination.message.contains("End condition reached") && termination.time > 1.4,
        "the run ended at t = {}: {:?}",
        termination.time,
        termination.message
    );
    assert!(result.data.iter().flatten().all(|value| value.is_finite()));
}
