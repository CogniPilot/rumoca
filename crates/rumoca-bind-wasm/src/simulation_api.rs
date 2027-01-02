pub(crate) mod experiment;

use crate::{
    WasmError, compile_cached_requested_model, compile_requested_model, qualify_input_model_name,
    set_input_document,
    source_root_api::{load_source_root_sources_in_session, load_workspace_sources_for_simulation},
    wasm_elapsed_ms, wasm_timing_start, with_singleton_session,
};
use rumoca_compile::{Session, compile::CompilationResult};
use rumoca_sim::{
    SimOptions, SimResult, SimSolverMode, SimulationRequestSummary, SimulationRunMetrics,
    build_simulation_metrics_value, build_simulation_payload, build_tunable_parameter_meta,
    finish_fmi_component, lower_correlated_for_native_execution_with_overrides,
    lower_dae_for_simulation, retained_fmi_component_wire, simulate_dae_with_diagnostics,
};
use std::borrow::Cow;
use wasm_bindgen::prelude::wasm_bindgen;

#[derive(Default, serde::Deserialize)]
#[serde(default, deny_unknown_fields)]
struct BatchSimulationOptions<'a> {
    t_end: f64,
    dt: f64,
    #[serde(borrow)]
    solver: Cow<'a, str>,
    output_variables: Option<Vec<String>>,
    /// Absent: the experiment annotation's tolerance, else the default.
    atol: Option<f64>,
    rtol: Option<f64>,
}

impl<'a> BatchSimulationOptions<'a> {
    fn parse(options_json: &'a str) -> Result<Self, WasmError> {
        let options: Self = serde_json::from_str(options_json)
            .map_err(|error| WasmError::new(format!("simulation options JSON error: {error}")))?;
        if options.output_variables.as_ref().is_some_and(|names| {
            names.is_empty() || names.iter().any(|name| name.trim().is_empty())
        }) {
            return Err(WasmError::new(
                "requested output variables must be a non-empty list of names",
            ));
        }
        for (name, value) in [("atol", options.atol), ("rtol", options.rtol)] {
            if value.is_some_and(|value| !value.is_finite() || value <= 0.0) {
                return Err(WasmError::new(format!(
                    "simulation {name} must be finite and positive"
                )));
            }
        }
        Ok(options)
    }
}

/// Shared canonical name for worker routing, including lazy backend selection.
#[wasm_bindgen]
pub fn canonical_simulation_solver(name: &str) -> Result<String, WasmError> {
    rumoca_core::canonical_solver_name(name)
        .map(str::to_owned)
        .map_err(|e| WasmError::new(e.to_string()))
}

/// Both source-backed batch entry points and the BDF lowering bridge use
/// zero as the legacy "take annotation/default" sentinel.
fn batch_options(
    result: &CompilationResult,
    t_end: f64,
    dt: f64,
    solver: &str,
) -> Result<(SimOptions, String), WasmError> {
    let requested = if solver.is_empty() {
        result.experiment_solver.as_deref().unwrap_or("auto")
    } else {
        solver
    };
    let canonical = canonical_simulation_solver(requested)?;
    if !dt.is_finite() || dt < 0.0 || !t_end.is_finite() || t_end < 0.0 {
        return Err(WasmError::new(
            "simulation t_end and dt must be finite and nonnegative",
        ));
    }
    let (opts, label) = build_simulation_options(result, t_end, dt, &canonical);
    if t_end != 0.0 && t_end <= opts.t_start {
        return Err(WasmError::new(
            "simulation t_end must be later than StartTime",
        ));
    }
    Ok((opts, label))
}

pub(crate) fn simulate_model_impl(
    source: &str,
    model_name: &str,
    t_end: f64,
    dt: f64,
    solver: &str,
    parameter_overrides_json: &str,
) -> Result<String, WasmError> {
    with_singleton_session(|session| {
        simulate_model_in_session(
            session,
            source,
            model_name,
            BatchSimulationOptions {
                t_end,
                dt,
                solver: solver.into(),
                output_variables: None,
                atol: None,
                rtol: None,
            },
            parameter_overrides_json,
        )
    })
}

/// Compile and simulate a Modelica model with JSON options.
/// The object accepts `t_end`, `dt`, `solver`, `output_variables`, `atol` and
/// `rtol`. A missing `atol` or `rtol` takes the experiment annotation's
/// tolerance, else the default; a given one must be finite and positive.
/// Unlike the workspace-source variant it leaves the session's sources as
/// they are.
#[wasm_bindgen]
pub fn simulate_model_with_options(
    source: &str,
    model_name: &str,
    options_json: &str,
    parameter_overrides_json: &str,
) -> Result<String, WasmError> {
    let options = BatchSimulationOptions::parse(options_json)?;
    with_singleton_session(|session| {
        simulate_model_in_session(
            session,
            source,
            model_name,
            options,
            parameter_overrides_json,
        )
    })
}

/// Compile a model and emit a `{ fmi_component, t_end, dt }` payload for the lazy
/// bdf addon (`@cognipilot/rumoca/bdf`). Lowered with the bdf
/// (`bdf`) solver mode so the structure matches what the addon runs. The
/// resolved `t_end`/`dt` (from the experiment annotation when the caller passes
/// 0) travel with the component, since its model description does not carry
/// experiment bounds.
pub(crate) fn lower_model_to_solve_json_impl(
    source: &str,
    model_name: &str,
    t_end: f64,
    dt: f64,
    parameter_overrides_json: &str,
) -> Result<String, WasmError> {
    with_singleton_session(|session| {
        set_input_document(session, source)?;
        let requested_model = qualify_input_model_name(session, model_name);
        let result = compile_requested_model(session, &requested_model)?;
        let (opts, _solver_label) = batch_options(&result, t_end, dt, "bdf")?;
        let parameter_overrides = parse_parameter_overrides(parameter_overrides_json)?;
        let mut override_opts = opts.clone();
        override_opts.param_overrides = parameter_overrides;
        let lowered =
            lower_correlated_for_native_execution_with_overrides(&result.dae, &override_opts)
                .map_err(|error| WasmError::new(format!("solve lowering error: {error}")))?;
        let component = finish_fmi_component(lowered)
            .map_err(|error| WasmError::new(format!("FMI component error: {error}")))?;
        let root = component.runtime_view().retain_assertion_root();
        let component_wire = retained_fmi_component_wire(&root)
            .map_err(|error| WasmError::new(format!("FMI component wire error: {error}")))?;
        let payload = serde_json::json!({
            "fmi_component": component_wire,
            "t_end": opts.t_end,
            "dt": opts.dt.unwrap_or(0.0),
        });
        serde_json::to_string(&payload).map_err(|e| WasmError::new(format!("JSON error: {e}")))
    })
}

pub(crate) fn simulate_model_with_workspace_sources_impl(
    source: &str,
    model_name: &str,
    workspace_sources_json: &str,
    t_end: f64,
    dt: f64,
    solver: &str,
    parameter_overrides_json: &str,
) -> Result<String, WasmError> {
    with_singleton_session(|session| {
        load_workspace_sources_for_simulation(session, workspace_sources_json)?;
        simulate_model_in_session(
            session,
            source,
            model_name,
            BatchSimulationOptions {
                t_end,
                dt,
                solver: solver.into(),
                output_variables: None,
                atol: None,
                rtol: None,
            },
            parameter_overrides_json,
        )
    })
}

pub(crate) fn simulate_model_with_workspace_sources_selected_impl(
    source: &str,
    model_name: &str,
    workspace_sources_json: &str,
    options_json: &str,
    parameter_overrides_json: &str,
) -> Result<String, WasmError> {
    let options = BatchSimulationOptions::parse(options_json)?;
    with_singleton_session(|session| {
        load_workspace_sources_for_simulation(session, workspace_sources_json)?;
        simulate_model_in_session(
            session,
            source,
            model_name,
            options,
            parameter_overrides_json,
        )
    })
}

pub(crate) fn model_parameter_metadata_impl(
    source: &str,
    model_name: &str,
) -> Result<String, WasmError> {
    with_singleton_session(|session| {
        model_parameter_metadata_in_session(session, source, model_name)
    })
}

pub(crate) fn model_parameter_metadata_with_workspace_sources_impl(
    source: &str,
    model_name: &str,
    workspace_sources_json: &str,
) -> Result<String, WasmError> {
    with_singleton_session(|session| {
        load_workspace_sources_for_simulation(session, workspace_sources_json)?;
        model_parameter_metadata_in_session(session, source, model_name)
    })
}

pub(crate) fn model_parameter_metadata_with_source_roots_impl(
    source: &str,
    model_name: &str,
    source_roots_json: &str,
) -> Result<String, WasmError> {
    with_singleton_session(|session| {
        load_source_root_sources_in_session(session, source_roots_json)?;
        model_parameter_metadata_in_session(session, source, model_name)
    })
}

fn simulate_model_in_session(
    session: &mut Session,
    source: &str,
    model_name: &str,
    options: BatchSimulationOptions<'_>,
    parameter_overrides_json: &str,
) -> Result<String, WasmError> {
    set_input_document(session, source)?;
    let requested_model = qualify_input_model_name(session, model_name);
    let result = compile_cached_requested_model(session, &requested_model)?;

    let (mut opts, solver_label) =
        batch_options(&result, options.t_end, options.dt, &options.solver)?;
    opts.output_variables = options.output_variables;
    opts.atol = options.atol.unwrap_or(opts.atol);
    opts.rtol = options.rtol.unwrap_or(opts.rtol);
    let parameter_overrides = parse_parameter_overrides(parameter_overrides_json)?;
    let sim_started = wasm_timing_start();
    let sim = run_simulation(&result, &opts, &parameter_overrides)?;
    let metrics = SimulationRunMetrics {
        simulate_seconds: Some(wasm_elapsed_ms(sim_started) as f64 / 1000.0),
        ..SimulationRunMetrics::default()
    };
    let request = SimulationRequestSummary {
        solver: solver_label,
        t_start: opts.t_start,
        t_end: opts.t_end,
        dt: opts.dt,
        rtol: opts.rtol,
        atol: opts.atol,
    };

    let output = serde_json::json!({
        "payload": build_simulation_payload(&sim, &request, &metrics),
        "metrics": build_simulation_metrics_value(&sim, &metrics),
    });
    serde_json::to_string(&output).map_err(|e| WasmError::new(format!("JSON error: {}", e)))
}

fn run_simulation(
    result: &CompilationResult,
    opts: &SimOptions,
    parameter_overrides: &[(String, f64)],
) -> Result<SimResult, WasmError> {
    if parameter_overrides.is_empty() {
        return simulate_dae_with_diagnostics(&result.dae, opts)
            .map_err(|error| WasmError::new(format!("Simulation error: {error}")));
    }
    let mut override_opts = opts.clone();
    override_opts.param_overrides = parameter_overrides.to_vec();
    simulate_dae_with_diagnostics(&result.dae, &override_opts)
        .map_err(|error| WasmError::new(format!("Simulation error: {error}")))
}

fn model_parameter_metadata_in_session(
    session: &mut Session,
    source: &str,
    model_name: &str,
) -> Result<String, WasmError> {
    set_input_document(session, source)?;
    let requested_model = qualify_input_model_name(session, model_name);
    let result = compile_cached_requested_model(session, &requested_model)?;
    let (opts, _) = build_simulation_options(&result, 0.0, 0.0, "auto");
    let solve_model = lower_dae_for_simulation(&result.dae, &opts)
        .map_err(|e| WasmError::new(format!("solve lowering error: {e}")))?;
    let metadata = build_tunable_parameter_meta(&result.dae, &solve_model)
        .map_err(|error| WasmError::new(format!("parameter metadata error: {error}")))?;
    serde_json::to_string(&metadata).map_err(|e| WasmError::new(format!("JSON error: {e}")))
}

pub(super) fn parse_parameter_overrides(json: &str) -> Result<Vec<(String, f64)>, WasmError> {
    let trimmed = json.trim();
    if trimmed.is_empty() || trimmed == "{}" || trimmed == "null" {
        return Ok(Vec::new());
    }
    let parsed: serde_json::Value = serde_json::from_str(trimmed)
        .map_err(|e| WasmError::new(format!("parameter override JSON error: {e}")))?;
    parameter_overrides_from_value(&parsed)
}

pub(crate) fn parameter_overrides_from_value(
    parsed: &serde_json::Value,
) -> Result<Vec<(String, f64)>, WasmError> {
    if parsed.is_null() {
        return Ok(Vec::new());
    }
    let Some(object) = parsed.as_object() else {
        return Err(WasmError::new("parameter overrides must be a JSON object"));
    };
    let mut overrides = Vec::with_capacity(object.len());
    for (name, value) in object {
        let Some(value) = value.as_f64() else {
            return Err(WasmError::new(format!(
                "parameter override `{name}` must be numeric"
            )));
        };
        if !value.is_finite() {
            return Err(WasmError::new(format!(
                "parameter override `{name}` is not finite"
            )));
        }
        overrides.push((name.clone(), value));
    }
    Ok(overrides)
}

pub(crate) fn build_simulation_options(
    result: &CompilationResult,
    t_end: f64,
    dt: f64,
    solver: &str,
) -> (SimOptions, String) {
    experiment::SimulationExperiment::from(result).simulation_options(t_end, dt, solver)
}

fn parse_wasm_solver_request(solver: &str) -> (SimSolverMode, String) {
    let (solver_mode, solver_label) = SimSolverMode::parse_request(Some(solver));
    if solver_mode == SimSolverMode::Auto {
        resolve_wasm_auto_solver(solver_label)
    } else {
        (solver_mode, solver_label)
    }
}

#[cfg(feature = "sim-rk45")]
fn resolve_wasm_auto_solver(solver_label: String) -> (SimSolverMode, String) {
    (SimSolverMode::RkLike, solver_label)
}

#[cfg(not(feature = "sim-rk45"))]
fn resolve_wasm_auto_solver(solver_label: String) -> (SimSolverMode, String) {
    (SimSolverMode::Auto, solver_label)
}
