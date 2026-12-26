//! Lazy BDF simulation addon for `@cognipilot/rumoca`.
//!
//! The main module lowers a model to a correlated FMI component. This module
//! replays that wire format and runs the same Rumoca BDF plugin as native
//! simulation. Keeping the sparse linear algebra in a separate module lets
//! the main package load on browsers without relaxed SIMD support.

use rumoca_ir_solve::fmi::FmiComponent;
use rumoca_solver::{
    SimOptions, SimSolverMode, SimulationRequestSummary, SimulationRunMetrics,
    build_simulation_payload,
};
use serde::Deserialize;
use wasm_bindgen::prelude::*;

/// The payload the main module's `lower_model_to_solve_json` produces: the
/// lowered component plus the resolved simulation time (which the component does
/// not itself carry, and which the main module resolves from the experiment
/// annotation when the caller defers).
#[derive(Deserialize)]
struct BdfInput {
    #[serde(deserialize_with = "rumoca_eval_solve::fmi_wire::deserialize_fmi_component")]
    fmi_component: FmiComponent,
    #[serde(default)]
    t_end: f64,
    #[serde(default)]
    dt: f64,
}

#[wasm_bindgen(start)]
pub fn start() {
    #[cfg(feature = "console_error_panic_hook")]
    console_error_panic_hook::set_once();
}

/// Simulate a pre-lowered model with the stiff/implicit BDF backend.
/// `input_json` is the `{ fmi_component, t_end, dt }` payload from the main
/// module's `lower_model_to_solve_json`. Returns the same `{ "payload": ... }`
/// JSON shape as the main module's `simulate_model`, so callers treat both
/// paths uniformly.
#[wasm_bindgen]
pub fn simulate_solve_model_bdf(input_json: &str) -> Result<String, JsValue> {
    let input: BdfInput = serde_json::from_str(input_json)
        .map_err(|e| JsValue::from_str(&format!("invalid bdf input JSON: {e}")))?;

    let defaults = SimOptions::default();
    let opts = SimOptions {
        solver_mode: SimSolverMode::Bdf,
        t_end: if input.t_end > 0.0 {
            input.t_end
        } else {
            defaults.t_end
        },
        dt: if input.dt > 0.0 { Some(input.dt) } else { None },
        ..defaults
    };

    let sim = rumoca_sim::simulate_fmi_component(input.fmi_component, &opts)
        .map_err(|e| JsValue::from_str(&format!("bdf simulation error: {e}")))?;

    let metrics = SimulationRunMetrics::default();
    let request = SimulationRequestSummary {
        solver: "bdf".to_string(),
        t_start: opts.t_start,
        t_end: opts.t_end,
        dt: opts.dt,
        rtol: opts.rtol,
        atol: opts.atol,
    };
    let output = serde_json::json!({
        "payload": build_simulation_payload(&sim, &request, &metrics),
    });
    serde_json::to_string(&output).map_err(|e| JsValue::from_str(&format!("JSON error: {e}")))
}
