mod numerical_observation;
mod prepared;

use std::cell::RefCell;

scheduled_executor_items! {
    use indexmap::IndexMap;
}
use rumoca_ir_dae as dae;

use crate::BuildSimulationTimings;
use rumoca_solver::fmi_me::numerical_observation::{ConstructionPurpose, SettingsCollector};
scheduled_executor_items! {
    use crate::SimulationSessionApi;
}
use crate::me_backend::{BackendSimulationSession, instance_config};
use crate::simulation_session::SessionState;

const BDF_INTEGRATOR: crate::me_backend::IntegratorFactory = crate::me_backend::IntegratorFactory {
    method: "bdf",
    backend: rumoca_solver::NumericalBackend::Bdf,
    model_jacobian_request: rumoca_solver::ModelStateJacobianRequest::FiniteAssembly,
    build: configured_integrator,
};
use crate::solve_lowering::SimulationDiagnosticError;
use crate::{SimError, SimFailureStage};

pub(crate) use numerical_observation::simulate_prepared_with_observation;
use numerical_observation::{
    build_simulation_with_observation, check_prepared_component_with_observation,
};

// Native-backend composition for the BDF host goes through the ONE shared
// sim-side admission gate,
// [`crate::native_execution::admitted_native_execution_backend`], exactly as
// on the rk-like path: `rumoca-solver-diffsol` only ever receives the opaque
// handle and can neither construct nor unwrap a backend of its own, and the
// interpreter-policy / zero-state withholding rules cannot drift between the
// two concrete paths.

fn configured_integrator(
    setup: rumoca_solver::fmi_me::MeNumericalSetup,
    options: crate::backend_options::ValidatedOptions,
    observation: Option<rumoca_solver::fmi_me::numerical_observation::AdapterWriter>,
    work: Option<rumoca_solver::fmi_me::MeWorkCountsSink>,
) -> Result<Box<dyn rumoca_solver::fmi_me::MeIntegratorBackend>, SimError> {
    let config = match options {
        crate::backend_options::ValidatedOptions::Defaults => {
            rumoca_solver_diffsol::DiffsolOptions::default()
        }
        crate::backend_options::ValidatedOptions::Bdf(config) => config,
        #[cfg(feature = "solver-rk45")]
        crate::backend_options::ValidatedOptions::Rk45(_) => {
            return Err(rumoca_solver::BackendOptionsError::ConcreteType {
                backend: rumoca_solver::NumericalBackend::Bdf,
            }
            .into());
        }
        #[cfg(feature = "solver-velimplicit")]
        crate::backend_options::ValidatedOptions::VelImplicit(_) => {
            return Err(rumoca_solver::BackendOptionsError::ConcreteType {
                backend: rumoca_solver::NumericalBackend::Bdf,
            }
            .into());
        }
        #[cfg(feature = "solver-rk45")]
        crate::backend_options::ValidatedOptions::FixedStep(_) => {
            return Err(rumoca_solver::BackendOptionsError::ConcreteType {
                backend: rumoca_solver::NumericalBackend::Bdf,
            }
            .into());
        }
    };
    match config.method {
        rumoca_solver_diffsol::DiffsolMethod::Bdf => Ok(
            rumoca_solver_diffsol::model_exchange_integrator_with_work_counts(
                setup,
                observation,
                work,
            ),
        ),
    }
}

pub struct PreparedSimulation {
    opts: rumoca_solver::SimOptions,
    root_location: rumoca_ir_solve::fmi::RootLocationPlan,
    execution: Option<rumoca_solver::SimExecutionReceipt>,
    retained: RefCell<rumoca_solver::fmi_me::session::MeRetainedComponent>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
#[cfg(all(feature = "solver-diffsol", feature = "solver-rk45"))]
pub(crate) enum BdfCapability {
    Eligible,
    InitialLinearizationUnavailable { reason: String },
}

#[cfg(all(feature = "solver-diffsol", feature = "solver-rk45"))]
pub(crate) enum SelectedAutoIntegrator {
    /// BDF, with the component the capability probe instantiated and checked
    /// under the simulation's own configuration when there was one to probe.
    Bdf(Option<Box<PreparedSimulation>>),
    RkLike,
}

#[cfg(all(feature = "solver-diffsol", feature = "solver-rk45"))]
pub(crate) fn assess_bdf_capability_with_observation(
    artifact: &rumoca_solver::fmi_me::MeModelArtifact,
    opts: &rumoca_solver::SimOptions,
    execution_backend: Option<rumoca_solver::fmi_me::MeExecutionBackend>,
    observation: Option<&SettingsCollector>,
) -> Result<(BdfCapability, Option<PreparedSimulation>), SimError> {
    if artifact.continuous_state_count() == 0 {
        return Ok((BdfCapability::Eligible, None));
    }
    // The probe is the BDF simulation's own component: the same admitted
    // backend and instance configuration, instantiated and checked once.
    let Ok(execution_backend) =
        rumoca_solver::fmi_me::admit_execution_backend(opts.execution_policy, execution_backend)
    else {
        return Ok((BdfCapability::Eligible, None));
    };
    let retained = rumoca_solver::fmi_me::session::MeRetainedComponent::instantiate(
        artifact.source(),
        &instance_config("bdf", opts)?
            .with_model_state_jacobian_request(BDF_INTEGRATOR.model_jacobian_request),
        execution_backend,
    )?;
    let prepared = PreparedSimulation {
        opts: opts.clone(),
        root_location: artifact.root_location(),
        execution: artifact.execution_receipt(),
        retained: RefCell::new(retained),
    };
    let capability = classify_bdf_capability(check_prepared_component_with_observation(
        &prepared,
        observation,
        ConstructionPurpose::AutoCapabilityProbe,
    ))?;
    Ok((capability, Some(prepared)))
}

#[cfg(all(feature = "solver-diffsol", feature = "solver-rk45"))]
fn classify_bdf_capability(probe: Result<(), SimError>) -> Result<BdfCapability, SimError> {
    match probe {
        Ok(()) => Ok(BdfCapability::Eligible),
        Err(SimError::ModelExchangeSession(
            rumoca_solver::fmi_me::session::MeSessionError::Component(error),
        )) => match error.into_kind() {
            rumoca_solver::fmi_me::MeError::DirectionalDerivativeUnavailable { reason } => {
                Ok(BdfCapability::InitialLinearizationUnavailable { reason })
            }
            other => Err(SimError::from(other)),
        },
        Err(error) => Err(error),
    }
}

/// Make the one importer-owned automatic integrator decision.
///
/// The returned discriminant is final for the run: callers dispatch once and
/// never reinterpret a later integration failure as permission to switch
/// solvers.
#[cfg(all(feature = "solver-diffsol", feature = "solver-rk45"))]
pub(crate) fn select_auto_integrator(
    artifact: &rumoca_solver::fmi_me::MeModelArtifact,
    opts: &rumoca_solver::SimOptions,
    execution_backend: Option<rumoca_solver::fmi_me::MeExecutionBackend>,
) -> Result<SelectedAutoIntegrator, SimError> {
    select_auto_integrator_with_observation(artifact, opts, execution_backend, None)
}

#[cfg(all(feature = "solver-diffsol", feature = "solver-rk45"))]
pub(crate) fn select_auto_integrator_with_observation(
    artifact: &rumoca_solver::fmi_me::MeModelArtifact,
    opts: &rumoca_solver::SimOptions,
    execution_backend: Option<rumoca_solver::fmi_me::MeExecutionBackend>,
    observation: Option<&SettingsCollector>,
) -> Result<SelectedAutoIntegrator, SimError> {
    match assess_bdf_capability_with_observation(artifact, opts, execution_backend, observation)? {
        (BdfCapability::Eligible, prepared) => {
            Ok(SelectedAutoIntegrator::Bdf(prepared.map(Box::new)))
        }
        (BdfCapability::InitialLinearizationUnavailable { reason }, _) => {
            tracing::debug!(
                target: "rumoca_sim::solver_selection",
                %reason,
                "auto selected rk-like because the initial BDF linearization is unavailable"
            );
            Ok(SelectedAutoIntegrator::RkLike)
        }
    }
}

#[cfg(all(test, feature = "solver-diffsol", feature = "solver-rk45"))]
mod auto_selection_tests;

pub fn build_simulation(
    dae_model: &dae::Dae,
    opts: &rumoca_solver::SimOptions,
) -> Result<PreparedSimulation, SimError> {
    build_simulation_with_stage_timing(dae_model, opts, |_| {}).map(|(prepared, _)| prepared)
}

pub fn build_simulation_with_stage_timing(
    dae_model: &dae::Dae,
    opts: &rumoca_solver::SimOptions,
    begin_stage: impl FnMut(&'static str),
) -> Result<(PreparedSimulation, BuildSimulationTimings), SimError> {
    build_simulation_with_stage_timing_and_lowered_model(dae_model, opts, begin_stage, |_| {})
}

/// Observe the exact immutable DAE/Solve pair before it becomes an FMI component.
pub fn build_simulation_with_stage_timing_and_lowered_model(
    dae_model: &dae::Dae,
    opts: &rumoca_solver::SimOptions,
    begin_stage: impl FnMut(&'static str),
    observe_lowered_model: impl FnMut(&rumoca_phase_solve::LoweredSolveModel<'_>),
) -> Result<(PreparedSimulation, BuildSimulationTimings), SimError> {
    build_simulation_with_observation(dae_model, opts, begin_stage, observe_lowered_model, None)
}

/// A prepared simulation for repeated runs: instantiated, with every lazily
/// compiled native owner compiled now by one warm-up initialization, so no run
/// pays a compile. The warm-up's own outcome is dropped, because the run that
/// meets a failing initialization reports it.
fn build_simulation_artifact(
    artifact: rumoca_solver::fmi_me::MeModelArtifact,
    opts: &rumoca_solver::SimOptions,
    execution_backend: Option<rumoca_solver::fmi_me::MeExecutionBackend>,
    observation: Option<&SettingsCollector>,
) -> Result<PreparedSimulation, SimError> {
    let prepared = instantiate_prepared_simulation(artifact, opts, execution_backend)?;
    drop(check_prepared_component_with_observation(
        &prepared,
        observation,
        ConstructionPurpose::PreparationCheck,
    ));
    Ok(prepared)
}

/// A prepared simulation that has not initialized its component: the one-shot
/// path simulates it at once, and its run compiles what it needs.
fn instantiate_prepared_simulation(
    artifact: rumoca_solver::fmi_me::MeModelArtifact,
    opts: &rumoca_solver::SimOptions,
    execution_backend: Option<rumoca_solver::fmi_me::MeExecutionBackend>,
) -> Result<PreparedSimulation, SimError> {
    crate::backend_options::validate_for_backend(opts, rumoca_solver::NumericalBackend::Bdf)?;
    let execution_backend =
        rumoca_solver::fmi_me::admit_execution_backend(opts.execution_policy, execution_backend)?;
    let retained = rumoca_solver::fmi_me::session::MeRetainedComponent::instantiate(
        artifact.source(),
        &instance_config("bdf", opts)?
            .with_model_state_jacobian_request(BDF_INTEGRATOR.model_jacobian_request),
        execution_backend,
    )?;
    let prepared = PreparedSimulation {
        opts: opts.clone(),
        root_location: artifact.root_location(),
        execution: artifact.execution_receipt(),
        retained: RefCell::new(retained),
    };
    Ok(prepared)
}

#[cfg(test)]
fn simulate_artifact(
    artifact: rumoca_solver::fmi_me::MeModelArtifact,
    opts: &rumoca_solver::SimOptions,
    execution_backend: Option<rumoca_solver::fmi_me::MeExecutionBackend>,
) -> Result<rumoca_solver::SimResult, SimError> {
    simulate_artifact_with_observation(artifact, opts, execution_backend, None)
}

pub(crate) fn simulate_artifact_with_observation(
    artifact: rumoca_solver::fmi_me::MeModelArtifact,
    opts: &rumoca_solver::SimOptions,
    execution_backend: Option<rumoca_solver::fmi_me::MeExecutionBackend>,
    observation: Option<&SettingsCollector>,
) -> Result<rumoca_solver::SimResult, SimError> {
    let prepared = instantiate_prepared_simulation(artifact, opts, execution_backend)
        .map_err(|error| error.at_stage(SimFailureStage::BackendBuild))?;
    simulate_prepared_with_observation(&prepared, observation)
}

fn simulate_prepared(prepared: &PreparedSimulation) -> Result<rumoca_solver::SimResult, SimError> {
    simulate_prepared_with_observation(prepared, None)
}

fn check_prepared_component(prepared: &PreparedSimulation) -> Result<(), SimError> {
    check_prepared_component_with_observation(prepared, None, ConstructionPurpose::PreparationCheck)
}

pub fn run_prepared_simulation(
    prepared: &PreparedSimulation,
) -> Result<rumoca_solver::SimResult, SimError> {
    prepared.run()
}

pub fn check_prepared_initialization(prepared: &PreparedSimulation) -> Result<(), SimError> {
    prepared.check_initialization()
}

/// Lower and instantiate a single DAE invocation. Only an explicitly
/// prepared simulation needs to warm up its component before the first run.
fn instantiate_one_shot(
    dae_model: &dae::Dae,
    opts: &rumoca_solver::SimOptions,
) -> Result<PreparedSimulation, SimulationDiagnosticError> {
    crate::backend_options::validate_for_backend(opts, BDF_INTEGRATOR.backend)?;
    crate::backend_build::within_backend_build(|| {
        let (artifact, backend) =
            crate::solve_lowering::lower_runtime_fmi_artifact(dae_model, opts)?;
        instantiate_prepared_simulation(artifact, opts, backend)
            .map_err(|error| error.at_stage(SimFailureStage::BackendBuild).into())
    })
}

pub fn check_initialization(
    dae_model: &dae::Dae,
    opts: &rumoca_solver::SimOptions,
) -> Result<(), SimError> {
    instantiate_one_shot(dae_model, opts)
        .map_err(diagnostic_sim_error)?
        .check_initialization()
}

pub fn simulate(
    dae_model: &dae::Dae,
    opts: &rumoca_solver::SimOptions,
) -> Result<rumoca_solver::SimResult, SimError> {
    simulate_with_diagnostics(dae_model, opts, None).map_err(diagnostic_sim_error)
}

pub use simulate as simulate_dae;

pub(crate) fn simulate_with_diagnostics(
    dae_model: &dae::Dae,
    opts: &rumoca_solver::SimOptions,
    observation: Option<&SettingsCollector>,
) -> Result<rumoca_solver::SimResult, SimulationDiagnosticError> {
    let prepared = instantiate_one_shot(dae_model, opts)?;
    simulate_prepared_with_observation(&prepared, observation)
        .map_err(SimulationDiagnosticError::from)
}

pub(crate) struct SimulationSession {
    inner: BackendSimulationSession,
}

impl SimulationSession {
    /// Build from one checked correlated FMI artifact, preserving the same
    /// component across solver selection and session construction.
    pub(crate) fn from_artifact(
        artifact: rumoca_solver::fmi_me::MeModelArtifact,
        opts: rumoca_solver::SimOptions,
        execution_backend: Option<rumoca_solver::fmi_me::MeExecutionBackend>,
    ) -> Result<Self, SimulationDiagnosticError> {
        let inner = BackendSimulationSession::new(
            artifact,
            &opts,
            execution_backend,
            "diffsol",
            BDF_INTEGRATOR,
        )
        .map_err(SimulationDiagnosticError::from)?;
        Ok(Self { inner })
    }

    pub(crate) fn set_inputs(&mut self, inputs: &[(&str, f64)]) -> Result<(), SimError> {
        self.inner.set_inputs(inputs)
    }

    pub(crate) fn advance_to(&mut self, target_time: f64) -> Result<(), SimError> {
        self.inner.advance_to(target_time)
    }

    pub(crate) fn ensure_end_time(&mut self, _target_time: f64) {}

    pub(crate) fn execution_receipt(&self) -> rumoca_solver::SimExecutionReceipt {
        self.inner.execution_receipt()
    }

    pub(crate) fn step(&mut self, dt: f64) -> Result<(), SimError> {
        if dt <= 0.0 {
            return Ok(());
        }
        self.advance_to(self.time() + dt)
    }

    pub(crate) fn reset(&mut self, t_start: f64) -> Result<(), SimError> {
        self.inner.reset(t_start)
    }

    pub(crate) fn time(&self) -> f64 {
        self.inner.time()
    }

    pub(crate) fn get(&self, name: &str) -> Result<Option<f64>, SimError> {
        self.inner.get(name)
    }

    pub(crate) fn state(&self) -> Result<SessionState, SimError> {
        Ok(SessionState {
            time: self.time(),
            values: self.inner.visible_values()?,
        })
    }

    pub(crate) fn visible_value_names(&self) -> Result<Vec<String>, SimError> {
        self.inner.visible_value_names()
    }

    pub(crate) fn visible_value_vector(&self, values: &mut Vec<f64>) -> Result<u64, SimError> {
        self.inner.visible_value_vector(values)
    }

    pub(crate) fn selected_values(&self, names: &[String]) -> Result<Vec<Option<f64>>, SimError> {
        self.inner.selected_values(names)
    }

    scheduled_executor_items! {
        pub(crate) fn values_for(&self, names: &[String]) -> Result<IndexMap<String, f64>, SimError> {
            self.inner.values_for(names)
        }
    }

    pub(crate) fn input_names(&self) -> &[String] {
        self.inner.input_names()
    }

    pub(crate) fn variable_names(&self) -> &[String] {
        self.inner.variable_names()
    }

    scheduled_executor_items! {
        pub(crate) fn max_schedule_advance_dt(&self) -> Option<f64> {
            None
        }
    }
}

/// Preserve the originating diagnostic code when adapting to the backend's
/// string-carrying error.
/// diagnostic, which also carries the runtime `EX0xx` codes (notably `EX003`
/// for a rejected parameter/start override — otherwise unreachable downstream,
/// because a re-derivation from the stringified `SimError` can only ever
/// produce the `EX001`/`EX002` fallbacks).
fn diagnostic_sim_error(err: SimulationDiagnosticError) -> SimError {
    // Carry the stage as typed data too. The `[CODE] ` tag is what the CLI
    // renders and what code-recovery reads back; the stage is what failure
    // classification consumes, so it must not have to re-parse that tag.
    match err {
        SimulationDiagnosticError::Simulation(error) => error,
        SimulationDiagnosticError::BackendOptions(error) => error.into(),
        error => {
            let stage = diagnostic_failure_stage(&error);
            SimError::SolveIr(format!("[{}] {error}", error.diagnostic_code())).at_stage(stage)
        }
    }
}

/// The simulation stage a lowering/preparation diagnostic belongs to, read off
/// the error variant rather than its rendered text.
fn diagnostic_failure_stage(err: &SimulationDiagnosticError) -> SimFailureStage {
    match err {
        SimulationDiagnosticError::SolveLowering(_) if err.is_structural() => {
            SimFailureStage::StructuralAnalysis
        }
        SimulationDiagnosticError::SolveLowering(_)
        | SimulationDiagnosticError::InvalidOverride { .. } => SimFailureStage::SolveLowering,
        SimulationDiagnosticError::RuntimePreparation { .. } => SimFailureStage::BackendBuild,
        SimulationDiagnosticError::Solver(_) => SimFailureStage::Integration,
        SimulationDiagnosticError::Simulation(error) => {
            error.stage().unwrap_or(SimFailureStage::Integration)
        }
        SimulationDiagnosticError::BackendOptions(_) => SimFailureStage::BackendBuild,
    }
}

scheduled_executor_items! {
    impl SimulationSessionApi for SimulationSession {
        type Error = SimError;

        fn reset(&mut self, t_start: f64) -> Result<(), Self::Error> {
            Self::reset(self, t_start)
        }

        fn set_inputs(&mut self, inputs: &[(&str, f64)]) -> Result<(), Self::Error> {
            Self::set_inputs(self, inputs)
        }

        fn ensure_end_time(&mut self, target_time: f64) {
            Self::ensure_end_time(self, target_time);
        }

        fn advance_to(&mut self, target_time: f64) -> Result<(), Self::Error> {
            Self::advance_to(self, target_time)
        }

        fn time(&self) -> f64 {
            Self::time(self)
        }

        fn get(&self, name: &str) -> Result<Option<f64>, Self::Error> {
            Self::get(self, name)
        }

        fn max_schedule_advance_dt(&self) -> Option<f64> {
            Self::max_schedule_advance_dt(self)
        }
    }
}

/// Discriminator tests for the diffsol native-composition evacuation
/// (SPEC_0041 §4, bound by SPEC_0029 §12).
///
/// These live in `rumoca-sim` deliberately: this crate legitimately owns the
/// `rumoca-exec-cranelift` dependency and the target/runtime composition, so a
/// counting wrapper around the real compiled backend is test fixture here and
/// would be contraband anywhere in `rumoca-solver-diffsol`.
#[cfg(all(test, not(target_arch = "wasm32")))]
mod native_policy_tests;
