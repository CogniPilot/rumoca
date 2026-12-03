//! The #686 report on the pinned MSL: `hl_p` reads the fields
//! `boilingcurve_p` wrote on the liquid branch of its `if` and leaves the
//! vapour-side fields unwritten. Each field is checked where it is read, so
//! the saturation properties follow the IAPWS-IF97 values, and a model whose
//! states are selected through the supplied derivatives of these functions
//! simulates.

use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

use super::msl_sim_regression::require_msl_compiler;

fn simulate(model: &str, source: &str, t_end: f64) -> SimResult {
    let compiled = require_msl_compiler()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error}"))
}

fn series<'result>(result: &'result SimResult, name: &str) -> &'result [f64] {
    let index = result
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("{name} is recorded"));
    &result.data[index]
}

fn assert_near(what: &str, actual: f64, expected: f64, tolerance: f64) {
    assert!(
        (actual - expected).abs() < tolerance,
        "{what} = {actual}, expected {expected}"
    );
}

/// 417.44 kJ/kg at 0.1 MPa and 504.68 kJ/kg at 0.2 MPa.
#[test]
fn if97_saturated_liquid_enthalpy_reads_only_the_written_boiling_curve_fields() {
    let source = "model W
  Real h = Modelica.Media.Water.IF97_Utilities.BaseIF97.Regions.hl_p(1e5*(1 + time));
end W;";
    let result = simulate("W", source, 1.0);
    let h = series(&result, "h");
    assert_near("h(0)", h[0], 417_440.0, 100.0);
    assert_near("h(1)", h[h.len() - 1], 504_680.0, 100.0);
}

/// The table in the report, at 10 bar, and the two-phase state at 2000 kJ/kg.
#[test]
fn if97_saturation_properties_at_ten_bar_match_the_tables() {
    let source = "model Saturation
  package IF97 = Modelica.Media.Water.IF97_Utilities.BaseIF97;
  Real p = 1e6*(1 + time);
  Real T = IF97.Basic.tsat(p);
  Real hl = IF97.Regions.hl_p(p);
  Real hv = IF97.Regions.hv_p(p);
  Real x = (2e6 - hl)/(hv - hl);
  Real d = Modelica.Media.Water.StandardWater.density_ph(p, 2e6);
end Saturation;";
    let result = simulate("Saturation", source, 0.1);
    assert_near("T", series(&result, "T")[0], 453.04, 0.01);
    assert_near("h'", series(&result, "hl")[0], 762.7e3, 100.0);
    assert_near("h''", series(&result, "hv")[0], 2777.1e3, 100.0);
    assert_near("x", series(&result, "x")[0], 0.614, 5e-4);
    assert_near("d", series(&result, "d")[0], 8.35, 5e-3);
}

/// The drum's states `p` and `V_l` are selected through `hvl_p_der` and
/// `rhovl_p_der`, which receive the boundary record's fields from the
/// functions they differentiate. At 5400 s the drum holds 89.6 bar, at the
/// saturation temperature of that pressure.
#[test]
fn the_drum_boiler_reaches_its_pressure_at_saturation() {
    let source = "model W
  extends Modelica.Fluid.Examples.DrumBoiler.DrumBoiler;
  Real Tsat = Modelica.Media.Water.IF97_Utilities.BaseIF97.Basic.tsat(evaporator.p);
end W;";
    let result = simulate("W", source, 5400.0);
    let last = |name: &str| series(&result, name)[result.times.len() - 1];
    assert_near("p", last("evaporator.p"), 89.6e5, 0.1e5);
    assert_near("T", last("evaporator.T"), last("Tsat"), 1e-3);
}
