//! WebGPU execution preparation: renders the `wgsl-ode` target and packs
//! everything a browser-side integrator needs into one JSON payload.

use std::cell::RefCell;

use wasm_bindgen::prelude::*;

use crate::simulation_api::build_simulation_options;
use crate::{
    WasmError, compile_requested_model, qualify_input_model_name, set_input_document,
    with_singleton_session,
};
use rumoca_compile::codegen::SolveTemplateRenderer;
use rumoca_compile::codegen::targets::{
    TargetBundle, TargetTemplateSource, validate_dae_target_capabilities,
    validate_solve_target_capabilities,
};

/// Last prepared model identity. Parameter updates validate against this, then
/// use full runtime lowering only when an update is requested.
struct GpuPrepCache {
    /// The exact source the prepared model was built from.
    ///
    /// Held by value and compared by value. This used to be a 64-bit hash of
    /// the source, which cannot decide the question the cache actually asks —
    /// "is this the same model?" — because a collision answers yes for a
    /// different one, and the answer gates reuse of an already-compiled shader.
    /// One session holds one model source, so keeping it costs a single string.
    source: String,
    model_name: String,
    t_start: f64,
}

thread_local! {
    static GPU_PREP_CACHE: RefCell<Option<GpuPrepCache>> = const { RefCell::new(None) };
}

/// Prepare a model for WebGPU execution.
///
/// Compiles `source`, lowers it to the Solve IR with simulation defaults
/// (honoring the model's `experiment` annotation like `simulate_model`),
/// renders the `wgsl-ode` builtin target, and returns a JSON object:
///
/// ```json
/// {
///   "wgsl": "...compute shader source...",
///   "layout": { ...the wgsl-ode layout manifest... },
///   "y0": [..], "p0": [..],
///   "n_states": 3,
///   "t_start": 0.0, "t_end": 1.0,
///   "dt": 0.1,
///   "internal_dt": 0.0125
/// }
/// ```
///
/// This API accepts explicit ODEs only. It settles supported initialization on
/// the CPU before dispatch. The device integrates the first `n_states` entries
/// of `y`, refreshes certified exact algebraic assignments and applies supported
/// single-clock updates. Other residual and event systems fail capability checks.
#[wasm_bindgen]
pub fn prepare_gpu_simulation(source: &str, model_name: &str) -> Result<String, WasmError> {
    with_singleton_session(|session| {
        set_input_document(session, source)?;
        let requested_model = qualify_input_model_name(session, model_name);
        let result = compile_requested_model(session, &requested_model)?;

        let bundle = TargetBundle::builtin("wgsl-ode")
            .ok_or_else(|| WasmError::new("wgsl-ode builtin target is missing"))?;
        let manifest = bundle
            .parse_manifest()
            .map_err(|error| WasmError::new(format!("wgsl-ode manifest failed: {error}")))?;
        let mut runtime_capabilities = manifest
            .capabilities
            .clone()
            .ok_or_else(|| WasmError::new("wgsl-ode manifest has no capability contract"))?;
        // The standalone shader cannot initialize itself. This composed API
        // provides that one capability by settling the checked initialization
        // problem on the CPU before returning y0/p0. Every shader capability
        // remains exactly as declared by the target manifest.
        runtime_capabilities.initialization = Some(true);
        validate_dae_target_capabilities(&result.dae, &manifest, &runtime_capabilities)
            .map_err(|error| WasmError::new(format!("wgsl-ode rejected model: {error}")))?;

        let (opts, _solver_label) = build_simulation_options(&result, 0.0, 0.0, "");
        let solve_model = rumoca_sim::lower_dae_for_gpu_preparation(&result.dae, &opts)
            .map_err(|e| WasmError::new(format!("Solve lowering failed: {e}")))?;
        validate_solve_target_capabilities(&solve_model.problem, &manifest, &runtime_capabilities)
            .map_err(|error| WasmError::new(format!("wgsl-ode rejected model: {error}")))?;

        // One shared lazy context for the WGSL and layout templates.
        let renderer =
            SolveTemplateRenderer::new(&solve_model.problem, &solve_model.artifacts, model_name)
                .map_err(|e| WasmError::new(format!("wgsl-ode context failed: {e}")))?;
        let render = |template_name: &str| -> Result<String, WasmError> {
            let template = bundle
                .template_source(template_name)
                .map_err(|e| WasmError::new(format!("{e}")))?;
            renderer
                .render(template.as_ref())
                .map_err(|e| WasmError::new(format!("wgsl-ode render failed: {e}")))
        };
        let wgsl = render("model_ode.wgsl.jinja")?;
        let layout_text = render("model_layout.json.jinja")?;
        let layout: serde_json::Value = serde_json::from_str(&layout_text)
            .map_err(|e| WasmError::new(format!("wgsl-ode layout is not JSON: {e}")))?;
        let state_count = solve_model.state_scalar_count();
        let state_names = solve_model
            .problem
            .solver_named_report(0..state_count)
            .map_err(|error| WasmError::new(error.to_string()))?;

        let mut variable_names = state_names.clone();
        variable_names.extend(
            (state_count..solve_model.problem.solver_scalar_count()).map(|slot| {
                solve_model
                    .problem
                    .solver_name(slot)
                    .unwrap_or_else(|| format!("y[{slot}]"))
            }),
        );

        // The GPU fixed-step RK4 driver uses `dt` as its output/sample interval
        // and `internal_dt` as its integration step. Models can set the latter
        // with `annotation(__rumoca(Solver(FixedStep=...)))`; otherwise the
        // driver keeps the old behavior and uses the output interval as the RK4
        // step.
        let dt = opts
            .dt
            .filter(|value| value.is_finite() && *value > 0.0)
            .unwrap_or_else(|| {
                const DEFAULT_GPU_OUTPUT_STEPS: f64 = 500.0;
                (opts.t_end - opts.t_start) / DEFAULT_GPU_OUTPUT_STEPS
            });
        let internal_dt = result
            .rumoca_solver_fixed_step
            .filter(|value| value.is_finite() && *value > 0.0)
            .unwrap_or(dt);

        // The lowered vectors hold declared start values; the browser starts
        // integrating from `y0` immediately and never runs an initialization
        // solve of its own, so the payload has to carry the *settled* state.
        // This is the same settle sequence `update_gpu_parameters` runs (and
        // the same the native runtime performs at simulation start): apply the
        // initialization updates, refresh relation memory, then the algebraic
        // and output slots. Without it a model whose profile comes from an
        // `initial equation` (every PDE demo: `u[i, j] = exp(...)`) would be
        // dispatched from an all-zero field.
        let (y0, p0) = rumoca_sim::refresh_prepared_vectors(&solve_model, opts.t_start, &[])
            .map_err(|e| WasmError::new(format!("GPU preparation settle failed: {e}")))?;

        let response = serde_json::json!({
            "wgsl": wgsl,
            "layout": layout,
            "var_layout": solve_model.problem.layout,
            "input_names": solve_model.problem.solve_layout.input_scalar_names().iter().collect::<Vec<_>>(),
            "y0": y0,
            "p0": p0,
            "n_states": state_count,
            "state_names": state_names,
            "variable_names": variable_names,
            "t_start": opts.t_start,
            "t_end": opts.t_end,
            "dt": dt,
            "internal_dt": internal_dt,
        });
        let text = serde_json::to_string(&response)
            .map_err(|e| WasmError::new(format!("JSON error: {e}")))?;
        GPU_PREP_CACHE.with(|cache| {
            *cache.borrow_mut() = Some(GpuPrepCache {
                source: source.to_string(),
                model_name: model_name.to_string(),
                t_start: opts.t_start,
            });
        });
        Ok(text)
    })
}

/// Re-settle prepared vectors for new parameter values. The initial GPU prepare
/// uses lean lowering, so updates perform full runtime lowering on demand.
/// `overrides_json` is a `{ "name": value }` object naming scalar parameters.
/// Returns `{ "y0": [...], "p0": [...] }`.
#[wasm_bindgen]
pub fn update_gpu_parameters(
    source: &str,
    model_name: &str,
    overrides_json: &str,
) -> Result<String, WasmError> {
    let overrides: std::collections::BTreeMap<String, f64> =
        serde_json::from_str(overrides_json)
            .map_err(|e| WasmError::new(format!("overrides must be {{name: value}}: {e}")))?;
    let mut staged_overrides = Vec::new();
    staged_overrides
        .try_reserve(overrides.len())
        .map_err(|_| WasmError::new("parameter override allocation overflow"))?;
    for override_entry in overrides {
        staged_overrides.push(override_entry);
    }
    let t_start = GPU_PREP_CACHE.with(|cache| {
        let cache = cache.borrow();
        let Some(prep) = cache.as_ref() else {
            return Err(WasmError::new(
                "no prepared GPU model in this session; run prepare_gpu_simulation first",
            ));
        };
        if prep.source != source || prep.model_name != model_name {
            return Err(WasmError::new(
                "the prepared GPU model does not match this source; run prepare_gpu_simulation again",
            ));
        }
        Ok(prep.t_start)
    })?;
    with_singleton_session(|session| {
        set_input_document(session, source)?;
        let requested_model = qualify_input_model_name(session, model_name);
        let result = compile_requested_model(session, &requested_model)?;
        let (mut opts, _solver_label) = build_simulation_options(&result, 0.0, 0.0, "");
        // Apply the overrides *during* lowering so parameter-derived array masks
        // (e.g. an immersed-boundary `sig` that depends on `aoa`) re-derive from the
        // new value at parameter-set time. `refresh_prepared_vectors` only re-settles
        // solver algebraics, not promoted derived parameters, so without this the
        // mask would stay frozen at the declared `aoa` until a full recompile.
        opts.param_overrides = staged_overrides.clone();
        let solve_model = rumoca_sim::lower_for_simulation_with_overrides(&result.dae, &opts)
            .map_err(|e| WasmError::new(format!("Solve lowering failed: {e}")))?;
        let (y0, p0) =
            rumoca_sim::refresh_prepared_vectors(&solve_model, t_start, &staged_overrides)
                .map_err(|e| WasmError::new(format!("parameter update failed: {e}")))?;
        serde_json::to_string(&serde_json::json!({ "y0": y0, "p0": p0 }))
            .map_err(|e| WasmError::new(format!("JSON error: {e}")))
    })
}
