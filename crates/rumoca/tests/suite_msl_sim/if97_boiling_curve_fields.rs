//! The #686 report on the pinned MSL: `hl_p` reads the fields
//! `boilingcurve_p` wrote on the liquid branch of its `if` and leaves the
//! vapour-side fields unwritten. Each field is checked where it is read, so
//! the saturated liquid enthalpy of water follows the IAPWS-IF97 values,
//! 417.44 kJ/kg at 0.1 MPa and 504.68 kJ/kg at 0.2 MPa.

use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

use super::msl_sim_regression::require_msl_compiler;

#[test]
fn if97_saturated_liquid_enthalpy_reads_only_the_written_boiling_curve_fields() {
    let source = "model W
  Real h = Modelica.Media.Water.IF97_Utilities.BaseIF97.Regions.hl_p(1e5*(1 + time));
end W;";
    let compiled = require_msl_compiler()
        .model("W")
        .compile_str(source, "W.mo")
        .unwrap_or_else(|error| panic!("W compiles: {error:?}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("W simulates: {error}"));
    let index = result
        .names
        .iter()
        .position(|name| name == "h")
        .expect("h is recorded");
    let h = &result.data[index];
    let (first, last) = (h[0], h[h.len() - 1]);
    assert!((first - 417_440.0).abs() < 100.0, "h(0) = {first} J/kg");
    assert!((last - 504_680.0).abs() < 100.0, "h(1) = {last} J/kg");
}
