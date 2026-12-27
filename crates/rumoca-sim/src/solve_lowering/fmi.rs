//! Checked DAE → checked FMI component, as one simulation-facade call.
//!
//! The component owns the same executable kernel simulation runs, so the
//! emitted `modelDescription.xml`, the generated C, and an in-process host all
//! address one storage inventory. Assembling that kernel is simulation
//! preparation, which is why the CLI reaches this through the `rumoca-sim`
//! facade rather than depending on a phase crate.

use rumoca_ir_dae as dae;
#[cfg(feature = "fmi")]
use rumoca_ir_solve::SolveArithmeticProfile;
use rumoca_ir_solve::fmi::FmiComponent;

use super::diagnostics::SimulationDiagnosticError;
#[cfg(feature = "fmi")]
use super::entry::{lower_correlated_for_fmi_export, lower_correlated_for_host_driven_inputs};

/// Finish the correlated phase lowering and admit the component to the requested backend.
#[cfg(any(feature = "solver-bdf", feature = "solver-rk45"))]
pub(crate) fn finish_runtime_fmi_artifact(
    lowered: rumoca_phase_solve::LoweredSolveModel<'_>,
    opts: &rumoca_solver::SimOptions,
) -> Result<
    (
        rumoca_solver::fmi_me::MeModelArtifact,
        Option<rumoca_solver::fmi_me::MeExecutionBackend>,
    ),
    SimulationDiagnosticError,
> {
    admit_runtime_component(finish_component(lowered)?, opts)
}

#[cfg(any(feature = "solver-bdf", feature = "solver-rk45"))]
pub(crate) fn admit_runtime_component(
    component: FmiComponent,
    opts: &rumoca_solver::SimOptions,
) -> Result<
    (
        rumoca_solver::fmi_me::MeModelArtifact,
        Option<rumoca_solver::fmi_me::MeExecutionBackend>,
    ),
    SimulationDiagnosticError,
> {
    let model = component.runtime_view().model();
    let execution_backend =
        crate::native_execution::admitted_native_execution_backend(opts, model)?;
    let receipt = crate::native_execution::execution_receipt(opts, model);
    Ok((
        rumoca_solver::fmi_me::MeModelArtifact::new(component).with_execution_receipt(receipt),
        execution_backend,
    ))
}

/// Canonical DAE-to-runtime-artifact path for callers that do not need stage
/// timing hooks. All solver dispatchers share it.
#[cfg(any(feature = "solver-bdf", feature = "solver-rk45"))]
pub(crate) fn lower_runtime_fmi_artifact(
    model: &dae::Dae,
    opts: &rumoca_solver::SimOptions,
) -> Result<
    (
        rumoca_solver::fmi_me::MeModelArtifact,
        Option<rumoca_solver::fmi_me::MeExecutionBackend>,
    ),
    SimulationDiagnosticError,
> {
    let instance = super::SimulationInstance::new(model, opts)?;
    let (lowered, _) = instance.lower(|_| {})?;
    finish_runtime_fmi_artifact(lowered, opts)
}

/// Prepare a generic host component, preserving absent external inputs.
#[cfg(feature = "fmi")]
pub fn lower_fmi_component(model: &dae::Dae) -> Result<FmiComponent, SimulationDiagnosticError> {
    finish_component(lower_correlated_for_host_driven_inputs(
        model,
        &rumoca_solver::SimOptions::default(),
        rumoca_ir_solve::RefreshProfile::default(),
    )?)
}

/// Package an FMI component with explicit checked instantiation defaults.
/// Source absence is preserved; inputs initialize before importer Set.
#[cfg(feature = "fmi")]
pub fn lower_fmi_export_component(
    model: &dae::Dae,
) -> Result<FmiComponent, SimulationDiagnosticError> {
    lower_fmi_export_component_for(
        model,
        rumoca_ir_solve::RefreshProfile::NativeCompact,
        SolveArithmeticProfile::BINARY64,
    )
}

/// Package an FMI component for the generated scalar C kernel.
///
/// The C kernel runs the event iteration of the scalar runtime, so the model is
/// lowered for the scalar consumer: call assertions own event roots (the
/// stateless native product has no event iteration and records them in the
/// status channel instead).
#[cfg(feature = "fmi")]
pub fn lower_fmi_c_export_component(
    model: &dae::Dae,
) -> Result<FmiComponent, SimulationDiagnosticError> {
    lower_fmi_c_export_component_with_call_arithmetic(model, SolveArithmeticProfile::BINARY64)
}

/// Select the checked arithmetic used inside generated C function bodies.
#[cfg(feature = "fmi")]
pub fn lower_fmi_c_export_component_with_call_arithmetic(
    model: &dae::Dae,
    call_arithmetic: SolveArithmeticProfile,
) -> Result<FmiComponent, SimulationDiagnosticError> {
    lower_fmi_export_component_for(
        model,
        rumoca_ir_solve::RefreshProfile::Scalar,
        call_arithmetic,
    )
}

/// Package an FMI component for the generated scalar C kernel of an
/// fmi-ls-dae export: the component also carries the DAE mode, or why the
/// model has none. Only a target that declares the mode asks for it.
#[cfg(feature = "fmi")]
pub fn lower_fmi_ls_dae_export_component(
    model: &dae::Dae,
    call_arithmetic: SolveArithmeticProfile,
) -> Result<FmiComponent, SimulationDiagnosticError> {
    let lowered = lower_correlated_for_fmi_export(
        model,
        &rumoca_solver::SimOptions::default(),
        rumoca_ir_solve::RefreshProfile::Scalar,
        call_arithmetic,
    )?;
    diagnosed(rumoca_phase_solve::fmi::finish_fmi_component_with_dae_mode(
        lowered,
    ))
}

#[cfg(feature = "fmi")]
fn lower_fmi_export_component_for(
    model: &dae::Dae,
    profile: rumoca_ir_solve::RefreshProfile,
    call_arithmetic: SolveArithmeticProfile,
) -> Result<FmiComponent, SimulationDiagnosticError> {
    let lowered = lower_correlated_for_fmi_export(
        model,
        &rumoca_solver::SimOptions::default(),
        profile,
        call_arithmetic,
    )?;
    finish_component(lowered)
}

pub(crate) fn finish_component(
    lowered: rumoca_phase_solve::LoweredSolveModel<'_>,
) -> Result<FmiComponent, SimulationDiagnosticError> {
    diagnosed(rumoca_phase_solve::fmi::finish_fmi_component(lowered))
}

fn diagnosed(
    component: Result<FmiComponent, rumoca_phase_solve::fmi::FmiLoweringError>,
) -> Result<FmiComponent, SimulationDiagnosticError> {
    component.map_err(|error| {
        let span = error.span();
        SimulationDiagnosticError::RuntimePreparation {
            message: error.to_string(),
            span,
        }
    })
}
