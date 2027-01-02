//! Resolve authored scenario paths and caller overrides once, before choosing a runner.
use super::{
    ModelInputArgs, ModelOptions, SimulateSolverMode, configured_model_name,
    configured_solver_label, parent_dir_or_current, resolve_path, scenario_launch,
};
use anyhow::Result;
use rumoca_sim::{SimSolverMode, scenario_config::SimulationConfig};
use std::path::{Path, PathBuf};

pub(crate) struct Selection<'a> {
    pub model_file: Option<&'a str>,
    pub options: &'a ModelOptions,
    pub t_end: Option<f64>,
    pub dt: Option<f64>,
    pub atol: Option<f64>,
    pub rtol: Option<f64>,
    pub solver: Option<SimulateSolverMode>,
}

pub(crate) struct Resolved {
    pub config: SimulationConfig,
    pub solver_mode: SimSolverMode,
    pub solver_label: String,
    pub(super) model_path: PathBuf,
    pub(super) model_name: String,
    pub(super) source_roots: Vec<PathBuf>,
    retain_parameter_guards: bool,
    numerics: bool,
}

impl Selection<'_> {
    pub(crate) fn resolve(self, config_path: &str) -> Result<Resolved> {
        let mut config = scenario_launch::load(config_path)?;

        let config_dir = parent_dir_or_current(Path::new(config_path));

        // Resolve model file: positional override > config [model].file.
        let model_path = self
            .model_file
            .map(PathBuf::from)
            .or_else(|| {
                config
                    .model
                    .as_ref()
                    .map(|m| resolve_path(config_dir, &m.file))
            })
            .ok_or_else(|| {
                anyhow::anyhow!(
                    "no model file specified: provide MODELICA_FILE or a [model].file in the config"
                )
            })?;
        config.sim.t_end = self.t_end.unwrap_or(config.sim.t_end);
        config.sim.dt = self.dt.unwrap_or(config.sim.dt);
        config.sim.atol = self.atol.or(config.sim.atol);
        config.sim.rtol = self.rtol.or(config.sim.rtol);
        config.validate_simulation_options()?;
        let model_name = configured_model_name(
            self.options.model.as_deref(),
            config.model.as_ref(),
            &model_path,
        );

        // Explicit flags belong to the caller. Only authored paths are scenario-relative.
        let source_roots: Vec<PathBuf> = if self.options.source_roots.is_empty() {
            config
                .source_roots
                .iter()
                .map(|root| resolve_path(config_dir, root))
                .collect()
        } else {
            self.options
                .source_roots
                .iter()
                .map(PathBuf::from)
                .collect()
        };
        let solver_label = configured_solver_label(self.solver, config.sim.solver.as_ref());
        rumoca_core::canonical_solver_name(&solver_label)?;
        let solver_mode = SimSolverMode::from_external_name(&solver_label);

        Ok(Resolved {
            config,
            model_path,
            model_name,
            source_roots,
            solver_mode,
            solver_label,
            retain_parameter_guards: self.options.retain_parameter_guards,
            numerics: self.options.numerics,
        })
    }
}

impl Resolved {
    pub(crate) fn batch_input(&self) -> (ModelInputArgs, Vec<(String, f64)>) {
        let input = ModelInputArgs {
            model_file: self.model_path.to_string_lossy().to_string(),
            options: ModelOptions {
                model: Some(self.model_name.clone()),
                source_roots: self
                    .source_roots
                    .iter()
                    .map(|path| path.to_string_lossy().to_string())
                    .collect(),
                retain_parameter_guards: self.retain_parameter_guards,
                numerics: self.numerics,
            },
        };
        let parameters = self
            .config
            .parameters
            .iter()
            .map(|(name, value)| (name.clone(), *value))
            .collect();
        (input, parameters)
    }
}
