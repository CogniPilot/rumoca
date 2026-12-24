//! The checked models the ME refresh view is built from.
//!
//! The view reads the same facts of either source: the checked FMI C
//! component, whose C settles the algebraic coordinates of one instance, or a
//! complete lowered model admitted to the kernel, whose target compiles the
//! same kernel for a device and runs it once per lane (SPEC_0044 ME-PROJ-001).

use rumoca_ir_solve as solve;

use super::super::scalar_program_plan::RegisterNumbering;
use crate::errors::CodegenError;

/// What the ME refresh view reads of one checked model.
pub(crate) trait RefreshSource {
    fn problem(&self) -> &solve::SolveProblem;
    fn artifacts(&self) -> &solve::SolveArtifacts;
    fn pure_calls(&self) -> &solve::SolvePureCallTable;
    /// The finite positive characteristic scale of one solver variable, the
    /// scale the linked algebraic projection uses.
    fn solver_variable_scale(&self, index: usize) -> f64;
    /// The initial solver vector and parameter values, the point at which the
    /// linked kernel resolves each reduced chart's state-binding rows.
    fn instantiation_point(&self) -> (&[f64], &[f64]);
    /// The dependency levels of the parameter bindings the kernel settles.
    fn parameter_binding_levels(&self) -> usize;
    /// Who orders the continuous-time evaluations of the rendered kernel.
    fn executor(&self) -> solve::RefreshExecutor;
    /// Whether the target of this source projects its accepted states onto
    /// the retained state manifold (`manifold_kernel`), so the refresh admits
    /// a model that retains one and its arena also holds that projection.
    fn projects_state_manifold(&self) -> bool;
    /// The register numbering of the kernel's scalar plans: the FMI
    /// component prints them through the C kernel alone, while a model's
    /// target may also print them through its own operation renderer.
    fn register_numbering(&self) -> RegisterNumbering;
    fn uses_endpoint_derivative(&self) -> bool {
        false
    }
    fn derivative_trial_remainder(&self) -> Option<&solve::ExactRefreshAssignmentSchedule> {
        None
    }
}

impl RefreshSource for solve::fmi::FmiCCodegenView {
    fn register_numbering(&self) -> RegisterNumbering {
        RegisterNumbering::CKernel
    }
    fn uses_endpoint_derivative(&self) -> bool {
        self.has_endpoint_derivative()
    }
    fn derivative_trial_remainder(&self) -> Option<&solve::ExactRefreshAssignmentSchedule> {
        Self::derivative_trial_remainder(self)
    }
    fn problem(&self) -> &solve::SolveProblem {
        Self::problem(self)
    }
    fn artifacts(&self) -> &solve::SolveArtifacts {
        Self::artifacts(self)
    }
    fn pure_calls(&self) -> &solve::SolvePureCallTable {
        Self::pure_calls(self)
    }
    fn solver_variable_scale(&self, index: usize) -> f64 {
        Self::solver_variable_scale(self, index)
    }
    fn instantiation_point(&self) -> (&[f64], &[f64]) {
        Self::instantiation_point(self)
    }
    fn parameter_binding_levels(&self) -> usize {
        Self::parameter_binding_levels(self)
    }
    /// An FMU's importer orders its trial evaluations.
    fn executor(&self) -> solve::RefreshExecutor {
        solve::RefreshExecutor::ImporterDriven
    }
    /// FMI 3 Model Exchange has no call that moves the continuous states at
    /// an accepted point, so the C component never projects them.
    fn projects_state_manifold(&self) -> bool {
        false
    }
}

/// A complete lowered model, without an FMI component, admitted to the C
/// kernel (SPEC_0044 ME-PROJ-001). Only an admitted model is a refresh source,
/// so no view is built from a model the kernel refuses. Its target runs its
/// own steps, so it projects each accepted state onto the retained manifold
/// (`manifold_kernel` over `solve_blocks.state_manifold`).
pub(crate) struct AdmittedSolveModel<'a> {
    model: &'a solve::SolveModel,
    bindings: solve::fmi::SolveBindingExecution,
}

impl<'a> AdmittedSolveModel<'a> {
    pub(crate) fn new(model: &'a solve::SolveModel) -> Result<Self, CodegenError> {
        crate::codegen::solve_renderer::require_builtin_fmi_template_domain(&model.problem)?;
        let bindings = solve::fmi::SolveBindingExecution::checked(model).map_err(|reason| {
            CodegenError::dae_preparation_failed(
                format!("unsupported-feature:projection-kernel: {reason}"),
                None,
            )
        })?;
        Ok(Self { model, bindings })
    }

    /// The admitted parameter bindings, from which the unit's includer renders
    /// its `rmc_apply_updates`.
    pub(crate) fn bindings(&self) -> &solve::fmi::SolveBindingExecution {
        &self.bindings
    }
}

impl RefreshSource for AdmittedSolveModel<'_> {
    fn register_numbering(&self) -> RegisterNumbering {
        RegisterNumbering::Issued
    }
    fn problem(&self) -> &solve::SolveProblem {
        &self.model.problem
    }
    fn artifacts(&self) -> &solve::SolveArtifacts {
        &self.model.artifacts
    }
    fn pure_calls(&self) -> &solve::SolvePureCallTable {
        &self.model.pure_calls
    }
    fn solver_variable_scale(&self, index: usize) -> f64 {
        self.model.solver_variable_scale(index)
    }
    fn instantiation_point(&self) -> (&[f64], &[f64]) {
        (&self.model.initial_y, &self.model.parameters)
    }
    fn parameter_binding_levels(&self) -> usize {
        self.bindings.levels()
    }
    /// The target's own integrator steps each lane.
    fn executor(&self) -> solve::RefreshExecutor {
        solve::RefreshExecutor::IntegratorDriven
    }
    fn projects_state_manifold(&self) -> bool {
        true
    }
}
