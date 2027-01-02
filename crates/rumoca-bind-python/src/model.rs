//! The Python `Model` hub — a presentation convenience over the compiled
//! artifact. Introspection, IR access, structure, codegen, and simulation all
//! hang off it, backed directly by the Rust `CompilationResult` (no JSON).

use crate::{CompileSession, Source};
use ::rumoca::CompilationResult as HighLevelCompilationResult;
use pyo3::prelude::*;
use pyo3::types::{PyBool, PyDict, PyFloat, PyInt};
use rumoca_compile::compile::{SessionConfig, StructuralOverride, VariableRole};
use std::collections::HashMap;
use std::rc::Rc;

use rumoca_sim::{SimOptions, SimSolverMode};

/// Solver controls, bundled so `Model.simulate` stays ergonomic without a long
/// argument list. The common `dt`/`solver` remain direct `simulate` kwargs and
/// override the config when both are set.
#[pyclass(module = "rumoca")]
#[derive(Clone, Default)]
pub struct SimConfig {
    #[pyo3(get, set)]
    pub solver: Option<String>,
    #[pyo3(get, set)]
    pub rtol: Option<f64>,
    #[pyo3(get, set)]
    pub atol: Option<f64>,
    #[pyo3(get, set)]
    pub dt: Option<f64>,
    #[pyo3(get, set)]
    pub max_wall_seconds: Option<f64>,
}

#[pymethods]
impl SimConfig {
    #[new]
    #[pyo3(signature = (*, solver=None, rtol=None, atol=None, dt=None, max_wall_seconds=None))]
    fn new(
        solver: Option<String>,
        rtol: Option<f64>,
        atol: Option<f64>,
        dt: Option<f64>,
        max_wall_seconds: Option<f64>,
    ) -> Self {
        Self {
            solver,
            rtol,
            atol,
            dt,
            max_wall_seconds,
        }
    }

    fn __repr__(&self) -> String {
        format!(
            "SimConfig(solver={:?}, rtol={:?}, atol={:?}, dt={:?}, max_wall_seconds={:?})",
            self.solver, self.rtol, self.atol, self.dt, self.max_wall_seconds
        )
    }
}

use crate::batch::{RunRequest, per_run, prefix_run_error, run_parallel, timed_simulation};
use crate::codegen::CodegenResult;
use crate::error::{ApiError, ApiResult};
use crate::gradient::GradientResult;
use crate::input_schedule::InputWindow;
use crate::linearization::Linearization;
use crate::metadata::{ParamView, ParameterInfo, VarView, VariableInfo};
use crate::result::Result as SimPyResult;
use crate::{PyRuntimeStringError, render_target_files};

/// Structural summary of a compiled model: variable/equation counts plus the
/// BLT (block lower-triangular) decomposition — how many blocks the solve splits
/// into and whether any are coupled algebraic loops.
#[pyclass(module = "rumoca")]
#[derive(Clone)]
pub struct StructuralInfo {
    #[pyo3(get)]
    pub n_states: usize,
    #[pyo3(get)]
    pub n_algebraic: usize,
    #[pyo3(get)]
    pub n_outputs: usize,
    #[pyo3(get)]
    pub n_equations: usize,
    #[pyo3(get)]
    pub n_unknowns: usize,
    #[pyo3(get)]
    pub is_balanced: bool,
    /// Whether the system is structurally non-singular (a full equation↔unknown
    /// matching exists). `False` means the BLT could not be built — the system is
    /// structurally singular, and the BLT fields below stay at zero.
    #[pyo3(get)]
    pub is_matched: bool,
    /// Number of BLT blocks the causalized solve splits into (`0` if unmatched).
    #[pyo3(get)]
    pub n_blocks: usize,
    /// Number of coupled blocks (algebraic loops solved simultaneously).
    #[pyo3(get)]
    pub n_algebraic_loops: usize,
    /// Size of the largest algebraic loop (`0` if there are none).
    #[pyo3(get)]
    pub largest_algebraic_loop: usize,
}

#[pymethods]
impl StructuralInfo {
    fn __repr__(&self) -> String {
        format!(
            "StructuralInfo(states={}, algebraic={}, outputs={}, equations={}, unknowns={}, \
             balanced={}, matched={}, blocks={}, algebraic_loops={})",
            self.n_states,
            self.n_algebraic,
            self.n_outputs,
            self.n_equations,
            self.n_unknowns,
            self.is_balanced,
            self.is_matched,
            self.n_blocks,
            self.n_algebraic_loops,
        )
    }
}

/// The inputs needed to *recompile* a model — retained so `with_params(
/// recompile=True)` can re-instantiate with structural overrides. Shared via
/// `Rc` so tunable handles don't copy the source.
pub(crate) struct RecompileContext {
    pub(crate) source: String,
    pub(crate) filename: String,
    pub(crate) roots: Vec<String>,
    /// Whether the session put rumoca's embedded numerics on the path.
    pub(crate) numerics: bool,
}

#[pyclass(module = "rumoca", unsendable)]
pub struct Model {
    name: String,
    // Shared so a tunable `with_params`/`with_start` handle reuses the compiled
    // structural artifact (a 100-point tunable sweep compiles once).
    result: Rc<HighLevelCompilationResult>,
    /// Source/roots to recompile from (for structural `with_params(recompile=)`).
    recompile: Rc<RecompileContext>,
    /// Pending tunable parameter overrides (from `with_params`), name→value.
    param_overrides: Vec<(String, f64)>,
    /// Pending state-start overrides (from `with_start`), name→value.
    start_overrides: Vec<(String, f64)>,
}

impl Model {
    pub(crate) fn new(
        name: String,
        result: HighLevelCompilationResult,
        recompile: RecompileContext,
    ) -> Self {
        Self::from_parts(name, result, Rc::new(recompile))
    }

    fn from_parts(
        name: String,
        result: HighLevelCompilationResult,
        recompile: Rc<RecompileContext>,
    ) -> Self {
        Self {
            name,
            result: Rc::new(result),
            recompile,
            param_overrides: Vec::new(),
            start_overrides: Vec::new(),
        }
    }

    /// A new handle sharing the same compiled artifact, with overrides merged in.
    pub(crate) fn with_checked_params(&self, pairs: &[(String, f64)]) -> ApiResult<Self> {
        self.validate_param_overrides(pairs)?;
        Ok(self.with_overrides(pairs, &[]))
    }

    fn with_overrides(
        &self,
        extra_params: &[(String, f64)],
        extra_start: &[(String, f64)],
    ) -> Self {
        Self {
            name: self.name.clone(),
            result: Rc::clone(&self.result),
            recompile: Rc::clone(&self.recompile),
            param_overrides: merge_overrides(&self.param_overrides, extra_params),
            start_overrides: merge_overrides(&self.start_overrides, extra_start),
        }
    }

    fn build_sim_options(
        &self,
        t_start: f64,
        t_end: f64,
        dt: Option<f64>,
        config: SimConfig,
    ) -> ApiResult<SimOptions> {
        if !t_start.is_finite() || !t_end.is_finite() || t_end <= t_start {
            return Err(ApiError::Sim(
                "t must define a finite, increasing interval".into(),
            ));
        }
        let dt = dt.or(config.dt);
        rumoca_core::scenario_config::validate_scenario_sim_numbers(
            None,
            dt,
            config.atol,
            config.rtol,
        )
        .map_err(ApiError::Sim)?;
        let solver = config
            .solver
            .as_deref()
            .map(rumoca_core::canonical_solver_name)
            .transpose()
            .map_err(|error| ApiError::Sim(error.to_string()))?;
        let (solver_mode, _label) = SimSolverMode::parse_request(solver);
        let mut opts = SimOptions {
            t_start,
            t_end,
            dt,
            solver_mode,
            ..SimOptions::default()
        };
        if let Some(rtol) = config.rtol {
            opts.rtol = rtol;
        }
        if let Some(atol) = config.atol {
            opts.atol = atol;
        }
        opts.max_wall_seconds = config.max_wall_seconds;
        Ok(opts)
    }
}

/// Convert an optional `{name: value}` mapping to override pairs.
fn to_pairs(map: Option<HashMap<String, f64>>) -> Vec<(String, f64)> {
    map.map(|m| m.into_iter().collect()).unwrap_or_default()
}

/// Every scalar name (`w[1]`, `w[2]`, … for an array) of the variables with
/// `role`, each paired with `tag` of its declaring variable.
pub(crate) fn scalar_names_with_role<T: Copy>(
    dae: &rumoca_ir_dae::Dae,
    role: VariableRole,
    tag: impl Fn(rumoca_ir_dae::VariableView<'_>) -> T,
) -> Vec<(String, T)> {
    dae.inspect(|view| {
        view.variables()
            .filter(|(_, variable)| variable.role() == role)
            .flat_map(|(_, variable)| {
                let value = tag(variable);
                (0..variable.scalar_count())
                    .filter_map(move |scalar| variable.scalar_name(scalar))
                    .map(move |name| (name, value))
            })
            .collect()
    })
}

/// The output interval a run records on: the requested `dt`, else the same
/// default the batch driver derives from the horizon. Callable inputs are
/// sampled on this grid.
pub(crate) fn output_interval(opts: &SimOptions) -> f64 {
    opts.dt
        .filter(|dt| dt.is_finite() && *dt > 0.0)
        .unwrap_or_else(|| ((opts.t_end - opts.t_start).abs() / 500.0).max(1.0e-3))
}

/// Convert an optional `**kwargs` dict to override pairs (each value as `f64`).
fn dict_to_pairs(dict: Option<&Bound<'_, PyDict>>) -> ApiResult<Vec<(String, f64)>> {
    match dict {
        Some(dict) => {
            let map: HashMap<String, f64> = dict.extract()?;
            Ok(map.into_iter().collect())
        }
        None => Ok(Vec::new()),
    }
}

/// Convert a `**kwargs` dict to typed structural overrides, preserving the
/// Python value kind (bool → Boolean, int → Integer, float → Real) so the
/// re-instantiated literal matches the parameter's declared type — e.g. an
/// Integer dimension stays an integer, a Boolean gate stays a boolean.
fn dict_to_structural(
    dict: Option<&Bound<'_, PyDict>>,
) -> ApiResult<Vec<(String, StructuralOverride)>> {
    let Some(dict) = dict else {
        return Ok(Vec::new());
    };
    let mut out = Vec::with_capacity(dict.len());
    for (key, value) in dict.iter() {
        let name: String = key.extract()?;
        // bool is a subclass of int in Python, so check it first.
        let value = if value.is_instance_of::<PyBool>() {
            StructuralOverride::Bool(value.extract()?)
        } else if value.is_instance_of::<PyInt>() {
            StructuralOverride::Int(value.extract()?)
        } else if value.is_instance_of::<PyFloat>() {
            StructuralOverride::Real(value.extract()?)
        } else {
            return Err(ApiError::StructuralParam(format!(
                "structural override {name:?} must be a bool, int, or float"
            )));
        };
        out.push((name, value));
    }
    Ok(out)
}

/// Merge override lists, last value winning per name, preserving first-seen order.
fn merge_overrides(base: &[(String, f64)], extra: &[(String, f64)]) -> Vec<(String, f64)> {
    let mut out: Vec<(String, f64)> = base.to_vec();
    for (name, value) in extra {
        if let Some(slot) = out.iter_mut().find(|(n, _)| n == name) {
            slot.1 = *value;
        } else {
            out.push((name.clone(), *value));
        }
    }
    out
}

/// Translate the `t` argument (float end, `(start, end)` tuple) into a
/// `(t_start, t_end)` pair.
pub(crate) fn parse_time_span(t: &Bound<'_, PyAny>) -> ApiResult<(f64, f64)> {
    if let Ok(end) = t.extract::<f64>() {
        return Ok((0.0, end));
    }
    if let Ok((start, end)) = t.extract::<(f64, f64)>() {
        return Ok((start, end));
    }
    Err(ApiError::Sim(
        "t must be a float end-time or a (start, end) tuple".to_string(),
    ))
}

#[pymethods]
impl Model {
    #[getter]
    fn name(&self) -> String {
        self.name.clone()
    }

    #[getter]
    fn states(&self) -> VarView {
        self.variables_with_role(VariableRole::State)
    }

    #[getter]
    fn algebraics(&self) -> VarView {
        self.variables_with_role(VariableRole::Algebraic)
    }

    #[getter]
    fn inputs(&self) -> VarView {
        self.variables_with_role(VariableRole::Input)
    }

    #[getter]
    fn outputs(&self) -> VarView {
        self.variables_with_role(VariableRole::Output)
    }

    #[getter]
    fn parameters(&self) -> ParamView {
        ParamView::new(self.result.dae.inspect(|view| {
            view.variables()
                .filter(|(_, variable)| variable.role() == VariableRole::Parameter)
                .map(|(_, variable)| ParameterInfo::from_variable(view, variable))
                .collect()
        }))
    }

    fn summary(&self) -> String {
        let (states, algebraics, inputs, outputs, parameters) = self.variable_role_counts();
        format!(
            "{} — {} states, {} algebraic, {} inputs, {} outputs, {} parameters",
            self.name, states, algebraics, inputs, outputs, parameters,
        )
    }

    fn structure(&self) -> StructuralInfo {
        let b = &self.result.balance_detail;
        let (n_eq, n_unk) = b.equations_unknowns();
        let (n_states, n_algebraic, _, n_outputs, _) = self.variable_role_counts();
        let mut info = StructuralInfo {
            n_states,
            n_algebraic,
            n_outputs,
            n_equations: n_eq,
            n_unknowns: n_unk,
            is_balanced: b.is_balanced(),
            is_matched: false,
            n_blocks: 0,
            n_algebraic_loops: 0,
            largest_algebraic_loop: 0,
        };
        // BLT decomposition from the same scalarized analysis `--inspect
        // structure` uses. A structurally singular system has no full matching,
        // so the report errors — leave the BLT fields at their unmatched defaults.
        if let Ok(report) =
            rumoca_sim::structural_report_for_dae(&self.result.dae, &SimOptions::default())
        {
            info.is_matched = true;
            // Source the scalar counts from the same (prepared) system the BLT
            // comes from, so equations/unknowns and blocks stay consistent.
            info.n_equations = report.n_equations;
            info.n_unknowns = report.n_unknowns;
            info.n_blocks = report.blocks.len();
            info.n_algebraic_loops = report.coupled_block_count();
            let largest = report.largest_coupled_block();
            // `largest_coupled_block` returns 1 for a fully-sequential system;
            // report 0 when there are no loops so the field reads honestly.
            info.largest_algebraic_loop = if info.n_algebraic_loops == 0 {
                0
            } else {
                largest
            };
        }
        info
    }

    #[pyo3(signature = (stage="dae"))]
    fn to_dict(
        &self,
        py: Python<'_>,
        stage: &str,
    ) -> std::result::Result<Py<PyAny>, PyRuntimeStringError> {
        let value = self.stage_value(stage)?;
        Ok(crate::json_value_to_py(py, &value))
    }

    #[pyo3(signature = (stage="dae", pretty=true))]
    fn to_json(
        &self,
        stage: &str,
        pretty: bool,
    ) -> std::result::Result<String, PyRuntimeStringError> {
        let value = self.stage_value(stage)?;
        if pretty {
            serde_json::to_string_pretty(&value)
        } else {
            serde_json::to_string(&value)
        }
        .map_err(|e| PyRuntimeStringError(format!("JSON error: {e}")))
    }

    #[pyo3(signature = (path, stage="dae"))]
    fn save_json(
        &self,
        path: &Bound<'_, PyAny>,
        stage: &str,
    ) -> std::result::Result<(), PyRuntimeStringError> {
        let path =
            crate::path_string(path).map_err(|error| PyRuntimeStringError(format!("{error}")))?;
        let text = self.to_json(stage, true)?;
        std::fs::write(&path, text)
            .map_err(|e| PyRuntimeStringError(format!("Failed to write {path}: {e}")))
    }

    /// Class provenance of every class-typed component instance, computed on
    /// request from the compile's resolved tree: a list of dicts with `path`,
    /// `class_name`, `declared_class`, `class_file`, `extends`, `redeclared`,
    /// `redeclare_modifiers`, `class_overrides`, `modifiers` and `parameters`.
    fn provenance(&self, py: Python<'_>) -> std::result::Result<Py<PyAny>, PyRuntimeStringError> {
        let records =
            rumoca_compile::compile::component_provenance(self.result.resolved.inner(), &self.name)
                .map_err(PyRuntimeStringError)?;
        let value = serde_json::to_value(&records)
            .map_err(|e| PyRuntimeStringError(format!("JSON error: {e}")))?;
        Ok(crate::json_value_to_py(py, &value))
    }

    /// Render a codegen target and return its single concatenated content string.
    /// Use [`Model::codegen`] for the per-file result.
    fn render(&self, target: &str) -> std::result::Result<String, PyRuntimeStringError> {
        let files = render_target_files(&self.result, &self.name, target)?;
        Ok(CodegenResult::new(
            target.to_string(),
            files,
            &self.recompile.filename,
            &self.name,
        )
        .joined_content())
    }

    fn codegen(&self, target: &str) -> std::result::Result<CodegenResult, PyRuntimeStringError> {
        let files = render_target_files(&self.result, &self.name, target)?;
        Ok(CodegenResult::new(
            target.to_string(),
            files,
            &self.recompile.filename,
            &self.name,
        ))
    }

    #[pyo3(signature = (
        t=None, *, dt=None, config=None, params=None, start=None, inputs=None
    ))]
    fn simulate(
        &self,
        t: Option<&Bound<'_, PyAny>>,
        dt: Option<f64>,
        config: Option<SimConfig>,
        params: Option<HashMap<String, f64>>,
        start: Option<HashMap<String, f64>>,
        inputs: Option<&Bound<'_, PyAny>>,
    ) -> ApiResult<SimPyResult> {
        let (t_start, t_end) = match t {
            Some(t) => parse_time_span(t)?,
            None => (0.0, 1.0),
        };
        let base = self.build_sim_options(t_start, t_end, dt, config.unwrap_or_default())?;
        let request = self.run_request(&base, params, start, inputs)?;

        // Release the GIL for the solve; `attach` is cheap when already held.
        // Bind `&Dae` before the closure so it captures a `Send` reference, not
        // the `!Send` `Rc`. The solver-neutral dispatcher honors `solver_mode`
        // (auto/bdf via bdf, rk-like via rk45), applying overrides identically.
        let dae = &self.result.dae;
        let (sim, simulate_seconds) =
            Python::attach(|py| py.detach(|| timed_simulation(dae, &request)));
        let sim = sim.map_err(ApiError::Sim)?;
        Ok(SimPyResult::from_sim(
            self.name.clone(),
            sim,
            None,
            Some(simulate_seconds),
        ))
    }

    /// Simulate one run per entry of `params` over the same horizon and solver
    /// configuration, without a Python round trip per run: the runs execute
    /// with the GIL released, spread over `workers` threads (default: the
    /// available cores). Results come back in `params` order.
    ///
    /// `start` and `inputs` are either one mapping shared by every run or a
    /// sequence with one mapping per run. A failed run raises
    /// `SimulationError` naming its index, unless `return_exceptions=True`, in
    /// which case its slot holds the `SimulationError` instance instead.
    ///
    /// Coverage exemption: reads and builds Python objects, which exist only under a Python
    /// interpreter the coverage run lacks; `tests/api_test.py` drives it in the
    /// `build-python-wheels` job.
    #[cfg_attr(coverage_nightly, coverage(off))]
    #[pyo3(signature = (
        params, t=None, *, dt=None, config=None, start=None, inputs=None, workers=None,
        return_exceptions=false
    ))]
    // SPEC_0021: Exception - the arguments are the Python keyword signature.
    #[allow(clippy::too_many_arguments)]
    fn simulate_batch(
        &self,
        py: Python<'_>,
        params: Vec<HashMap<String, f64>>,
        t: Option<&Bound<'_, PyAny>>,
        dt: Option<f64>,
        config: Option<SimConfig>,
        start: Option<&Bound<'_, PyAny>>,
        inputs: Option<&Bound<'_, PyAny>>,
        workers: Option<usize>,
        return_exceptions: bool,
    ) -> ApiResult<Vec<Py<PyAny>>> {
        let (t_start, t_end) = match t {
            Some(t) => parse_time_span(t)?,
            None => (0.0, 1.0),
        };
        let base = self.build_sim_options(t_start, t_end, dt, config.unwrap_or_default())?;
        let runs = params.len();
        let starts = per_run(start, runs, "start")?;
        let inputs = per_run(inputs, runs, "inputs")?;
        let mut requests = Vec::with_capacity(runs);
        for (index, params) in params.into_iter().enumerate() {
            let start = match &starts[index] {
                Some(start) => Some(start.extract::<HashMap<String, f64>>()?),
                None => None,
            };
            let request = self
                .run_request(&base, Some(params), start, inputs[index].as_ref())
                .map_err(|error| prefix_run_error(py, index, error))?;
            requests.push(request);
        }

        let workers = workers
            .unwrap_or_else(|| std::thread::available_parallelism().map_or(1, usize::from))
            .clamp(1, runs.max(1));
        let dae = &self.result.dae;
        let outcomes = py.detach(|| run_parallel(dae, &requests, workers));

        let mut results = Vec::with_capacity(runs);
        for (index, (outcome, seconds)) in outcomes.into_iter().enumerate() {
            let failure = match outcome {
                Ok(sim) => {
                    let result = SimPyResult::from_sim(self.name.clone(), sim, None, Some(seconds));
                    results.push(Py::new(py, result)?.into_any());
                    continue;
                }
                Err(message) => PyErr::from(ApiError::Sim(format!("run {index}: {message}"))),
            };
            if !return_exceptions {
                return Err(ApiError::Py(failure));
            }
            results.push(failure.into_value(py).into_any());
        }
        Ok(results)
    }

    /// Linearize the compiled model at named state and input values.
    #[pyo3(signature = (*, at=None, t=0.0))]
    fn linearize(&self, at: Option<HashMap<String, f64>>, t: f64) -> ApiResult<Linearization> {
        let point = merge_overrides(&self.start_overrides, &to_pairs(at));
        if !t.is_finite() || point.iter().any(|(_, value)| !value.is_finite()) {
            return Err(ApiError::Sim(
                "linearization time and operating values must be finite".to_string(),
            ));
        }
        self.validate_param_overrides(&self.param_overrides)?;
        let opts = SimOptions {
            param_overrides: self.param_overrides.clone(),
            ..SimOptions::default()
        };
        let dae = &self.result.dae;
        let matrices = Python::attach(|py| {
            py.detach(|| rumoca_sim::linearization_for_dae(dae, &opts, &point, t))
        })
        .map_err(|error| ApiError::Sim(format!("{error}")))?;
        Ok(Linearization::new(self.name.clone(), matrices))
    }

    /// Evaluate the generated stateless Modelica function call at its sole point.
    fn _function_values(
        &self,
        inputs: HashMap<String, f64>,
    ) -> ApiResult<std::collections::BTreeMap<String, f64>> {
        let dae = &self.result.dae;
        let options = SimOptions {
            initial_inputs: to_pairs(Some(inputs)),
            ..SimOptions::default()
        };
        let probe =
            Python::attach(|py| py.detach(|| rumoca_sim::eval_dae_at(dae, &options, &[], 0.0)))
                .map_err(|error| ApiError::Sim(error.to_string()))?;
        if let Some(error) = probe.report.error {
            return Err(ApiError::Sim(error));
        }
        Ok(probe
            .report
            .solver_y
            .into_iter()
            .map(|slot| (slot.name, slot.value))
            .collect())
    }

    /// Steady-state gradient `d(objective)/dp` of a solver-y variable (a state or
    /// solver algebraic) with respect to the model's tunable parameters, at a
    /// settled linearization point.
    ///
    /// `state` names the settled point (state name → value); any state omitted
    /// keeps its model initial value, so for a model whose initial values already
    /// sit at steady state you can call this with no `state`. `t` is the
    /// linearization time. `mode` selects `"forward"` (implicit-function
    /// sensitivity; cheap when parameters are few) or `"adjoint"`/`"reverse"`
    /// (matrix-free reverse adjoint; cost independent of parameter count). Both
    /// return the same gradient.
    ///
    /// Tunable-parameter overrides from [`Model::with_params`] linearize the
    /// gradient at the overridden values. The result is only meaningful at/near a
    /// steady state `f(y, p) = 0`; the caller is responsible for supplying a
    /// settled `state`.
    #[pyo3(signature = (objective, *, state=None, t=0.0, mode="forward"))]
    fn objective_gradient(
        &self,
        objective: &str,
        state: Option<HashMap<String, f64>>,
        t: f64,
        mode: &str,
    ) -> ApiResult<GradientResult> {
        let adjoint = match mode {
            "forward" => false,
            "adjoint" | "reverse" => true,
            other => {
                return Err(ApiError::Sim(format!(
                    "unknown gradient mode {other:?}; expected \"forward\" or \"adjoint\""
                )));
            }
        };

        // The linearization state point: model start handles merged with call-time
        // `state` (call-time wins), validated as real state names before use.
        let state_point = merge_overrides(&self.start_overrides, &to_pairs(state));
        self.validate_start_overrides(&state_point)?;
        // Tunable-parameter overrides carry into the lowering (honored by the
        // overrides-aware probe); validate them up front for a precise error.
        self.validate_param_overrides(&self.param_overrides)?;

        let opts = SimOptions {
            param_overrides: self.param_overrides.clone(),
            ..SimOptions::default()
        };

        let dae = &self.result.dae;
        let probe = if adjoint {
            rumoca_sim::steady_state_adjoint_objective_gradient_for_dae(
                dae,
                &opts,
                &state_point,
                objective,
                t,
            )
        } else {
            rumoca_sim::steady_state_objective_gradient_for_dae(
                dae,
                &opts,
                &state_point,
                objective,
                t,
            )
        }
        .map_err(|e| ApiError::Sim(format!("{e}")))?;

        // Surface a gradient-evaluation error (e.g. a non-solver-y objective, an
        // unsettled/singular point) as a typed exception rather than an empty
        // result the caller might read as a zero gradient.
        if let Some(error) = &probe.report.error {
            return Err(ApiError::Sim(error.clone()));
        }
        Ok(GradientResult::from_probe(self.name.clone(), mode, probe))
    }

    // ── live symbolic exports — both consume the checked Solve program. The
    // removed DAE-template schema is not reconstructed for language backends.
    #[pyo3(signature = ())]
    fn to_casadi(&self) -> ApiResult<Py<PyAny>> {
        self.live_export("build_casadi", "casadi-ode", "solve")
    }

    #[pyo3(signature = ())]
    fn to_jax(&self) -> ApiResult<Py<PyAny>> {
        self.live_export("build_jax", "jax-ode", "solve")
    }

    /// A new `Model` handle with tunable parameter overrides applied at the next
    /// `simulate` — sharing this model's compiled artifact, so a tunable sweep
    /// compiles once. `recompile=True` (structural re-instantiation) is the
    /// compile-API path and not yet available.
    #[pyo3(signature = (*, recompile=false, **overrides))]
    fn with_params(
        &self,
        recompile: bool,
        overrides: Option<Bound<'_, PyDict>>,
    ) -> ApiResult<Model> {
        if recompile {
            // Structural override: re-instantiate with the values injected at the
            // root (re-evaluates dimensions / conditional components).
            let structural = dict_to_structural(overrides.as_ref())?;
            return self.recompile_with_structural(&structural);
        }
        let pairs = dict_to_pairs(overrides.as_ref())?;
        // Fail fast: a tunable handle must only carry validly-tunable overrides.
        self.with_checked_params(&pairs)
    }

    /// A new `Model` handle with state start-value overrides (initial-guess
    /// seeds for the init solve) applied at the next `simulate`.
    #[pyo3(signature = (**overrides))]
    fn with_start(&self, overrides: Option<Bound<'_, PyDict>>) -> ApiResult<Model> {
        let pairs = dict_to_pairs(overrides.as_ref())?;
        // Fail fast, mirroring `with_params`: reject unknown state names now.
        self.validate_start_overrides(&pairs)?;
        Ok(self.with_overrides(&[], &pairs))
    }

    fn __repr__(&self) -> String {
        format!("Model({})", self.summary())
    }

    fn _repr_html_(&self) -> String {
        let (states, algebraics, inputs, outputs, parameters) = self.variable_role_counts();
        format!(
            "<b>Model</b> <code>{}</code><ul>\
             <li>{} states</li><li>{} algebraic</li><li>{} inputs</li>\
             <li>{} outputs</li><li>{} parameters</li></ul>",
            self.name, states, algebraics, inputs, outputs, parameters,
        )
    }
}

impl Model {
    /// One run's request: `base` (horizon + solver config) with this handle's
    /// overrides merged under the call-time ones (call-time wins), all
    /// validated, plus the input schedule when `inputs` was passed.
    ///
    /// Coverage exemption: reads Python objects, which exist only under a Python
    /// interpreter the coverage run lacks; `tests/api_test.py` drives it in the
    /// `build-python-wheels` job.
    #[cfg_attr(coverage_nightly, coverage(off))]
    fn run_request(
        &self,
        base: &SimOptions,
        params: Option<HashMap<String, f64>>,
        start: Option<HashMap<String, f64>>,
        inputs: Option<&Bound<'_, PyAny>>,
    ) -> ApiResult<RunRequest> {
        let param_overrides = merge_overrides(&self.param_overrides, &to_pairs(params));
        let start_overrides = merge_overrides(&self.start_overrides, &to_pairs(start));
        self.validate_param_overrides(&param_overrides)?;
        self.validate_start_overrides(&start_overrides)?;
        let mut opts = base.clone();
        opts.param_overrides = param_overrides;
        opts.start_overrides = start_overrides;
        let schedule = match inputs {
            None => None,
            Some(inputs) => {
                let dae = &self.result.dae;
                let known: Vec<String> = scalar_names_with_role(dae, VariableRole::Input, |_| ())
                    .into_iter()
                    .map(|(name, ())| name)
                    .collect();
                let window = InputWindow {
                    t_start: opts.t_start,
                    t_end: opts.t_end,
                    sample_dt: output_interval(&opts),
                };
                Some(crate::input_schedule::input_schedule(
                    inputs, &known, &window,
                )?)
            }
        };
        Ok(RunRequest { opts, schedule })
    }

    fn variables_with_role(&self, role: VariableRole) -> VarView {
        VarView::new(self.result.dae.inspect(|view| {
            view.variables()
                .filter(|(_, variable)| variable.role() == role)
                .map(|(_, variable)| VariableInfo::from_variable(view, variable))
                .collect()
        }))
    }

    fn variable_role_counts(&self) -> (usize, usize, usize, usize, usize) {
        self.result.dae.inspect(|view| {
            let mut counts = (0, 0, 0, 0, 0);
            for (_, variable) in view.variables() {
                increment_role_count(&mut counts, variable.role());
            }
            counts
        })
    }

    /// Validate tunable parameter overrides against the compiled model, raising a
    /// precise typed error: unknown name (`KeyError`) or structural parameter
    /// (`StructuralParamError`, needs recompile). Dependent parameters (e.g.
    /// `b = 2*a`) are *not* rejected here — the sim layer propagates the override
    /// to them, and rejects only if a dependent genuinely can't be re-evaluated.
    fn validate_param_overrides(&self, overrides: &[(String, f64)]) -> ApiResult<()> {
        if overrides.is_empty() {
            return Ok(());
        }
        // Overrides are keyed by scalar name, so an array parameter's elements
        // (`w[3]`) are individually overridable, exactly as the sim layer keys them.
        let params =
            scalar_names_with_role(&self.result.dae, VariableRole::Parameter, |variable| {
                variable.is_tunable()
            });
        for (name, _) in overrides {
            let is_tunable = params
                .iter()
                .find(|(key, _)| key == name)
                .map(|(_, is_tunable)| *is_tunable);
            match is_tunable {
                None => {
                    let names: Vec<String> = params.iter().map(|(name, _)| name.clone()).collect();
                    return Err(ApiError::Py(pyo3::exceptions::PyKeyError::new_err(
                        crate::unknown_scalar_message("parameter", name, &names),
                    )));
                }
                Some(false) => {
                    return Err(ApiError::StructuralParam(format!(
                        "{name:?} is a structural parameter (it affects sizing/instantiation); \
                         change it by recompiling, not by a simulation override"
                    )));
                }
                Some(true) => {}
            }
        }
        Ok(())
    }

    /// Validate state start-value overrides: each name must be a declared state
    /// (a subscripted spelling like `v[1]` resolves to its base state `v`). An
    /// unknown name raises `KeyError`, matching the parameter-override path.
    fn validate_start_overrides(&self, overrides: &[(String, f64)]) -> ApiResult<()> {
        if overrides.is_empty() {
            return Ok(());
        }
        let states = self.result.dae.inspect(|view| {
            view.variables()
                .filter(|(_, variable)| variable.role() == VariableRole::State)
                .map(|(_, variable)| variable.name().to_string())
                .collect::<Vec<_>>()
        });
        for (name, _) in overrides {
            let base = name.split('[').next().unwrap_or(name);
            let known = states.iter().any(|key| key == name || key == base);
            if !known {
                return Err(ApiError::Py(pyo3::exceptions::PyKeyError::new_err(
                    crate::unknown_name_message("state", name, &states),
                )));
            }
        }
        Ok(())
    }

    /// Re-instantiate this model with structural parameter overrides injected at
    /// the root, returning a fresh `Model`. Uses the compile-API
    /// `set_structural_overrides` (synthetic root modification) so dimensions and
    /// conditional components re-evaluate — never source edits or IR patches.
    fn recompile_with_structural(
        &self,
        overrides: &[(String, StructuralOverride)],
    ) -> ApiResult<Model> {
        let ctx = &self.recompile;
        let mut session = CompileSession::new(SessionConfig {
            user_numerics: ctx.numerics,
            ..SessionConfig::default()
        });
        session.compiler.set_structural_overrides(overrides);
        let (result, name) = crate::compile_source_in_session(
            &mut session,
            &ctx.source,
            Some(&self.name),
            Source::Inline(&ctx.filename),
            &ctx.roots,
        )
        .map_err(|e| ApiError::Compile(e.0))?;
        // The recompiled model has identical source/filename/roots — share the
        // recompile context rather than cloning the source again.
        Ok(Model::from_parts(name, result, Rc::clone(&self.recompile)))
    }

    /// Render a python codegen target in memory and hand its source to the
    /// `rumoca._export` builder, which exec+wraps it into a live typed object.
    fn live_export(&self, builder: &str, target: &str, form: &str) -> ApiResult<Py<PyAny>> {
        let files = render_target_files(&self.result, &self.name, target)?;
        let content = files
            .iter()
            .find(|file| file.path.ends_with(".py"))
            .ok_or_else(|| {
                ApiError::Compile("symbolic target emitted no Python module".to_string())
            })?;
        let receipt = if target == "jax-ode" {
            Some(
                files
                    .iter()
                    .find(|file| file.path.ends_with("_jax_abi.json"))
                    .ok_or_else(|| {
                        ApiError::Compile("JAX target emitted no ABI receipt".to_string())
                    })?,
            )
        } else {
            None
        };
        Python::attach(|py| {
            let module = py.import("rumoca._export")?;
            let obj = if let Some(receipt) = receipt {
                module.call_method1(
                    builder,
                    (
                        content.content.as_str(),
                        self.name.clone(),
                        form,
                        &receipt.content,
                    ),
                )?
            } else {
                module.call_method1(builder, (content.content.as_str(), self.name.clone(), form))?
            };
            Ok(obj.into_any().unbind())
        })
    }

    fn stage_value(
        &self,
        stage: &str,
    ) -> std::result::Result<serde_json::Value, PyRuntimeStringError> {
        match stage {
            "dae" => serde_json::to_value(&self.result.dae),
            "flat" => serde_json::to_value(&self.result.flat),
            other => {
                return Err(PyRuntimeStringError(format!(
                    "stage {other:?} is not yet available via to_dict/to_json (have: \"dae\", \"flat\"); \
                     use codegen()/render() for solve-stage targets"
                )));
            }
        }
        .map_err(|e| PyRuntimeStringError(format!("JSON error: {e}")))
    }
}

fn increment_role_count(counts: &mut (usize, usize, usize, usize, usize), role: VariableRole) {
    match role {
        VariableRole::State => counts.0 += 1,
        VariableRole::Algebraic => counts.1 += 1,
        VariableRole::Input => counts.2 += 1,
        VariableRole::Output => counts.3 += 1,
        VariableRole::Parameter => counts.4 += 1,
        VariableRole::Constant | VariableRole::DiscreteReal | VariableRole::DiscreteValue => {}
    }
}
