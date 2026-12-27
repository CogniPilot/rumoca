//! One immutable choice of parameters shared by the native integrators.
//! Mutable components and sensitivity problems use the open lowering entry.

use std::collections::HashMap;

use rumoca_ir_dae as dae;
use rumoca_solver::SimOptions;

use super::SimulationDiagnosticError;
use super::entry::lower_correlated_for_simulation_with_stage_timing_and_param_overrides;
use super::overrides::{apply_correlated_simulation_overrides, tunable_param_overrides};
use crate::BuildSimulationTimings;

pub(crate) struct SimulationInstance<'a> {
    source: &'a dae::Dae,
    options: &'a SimOptions,
    bound: Option<dae::Dae>,
    overrides: HashMap<String, f64>,
    binding_seconds: f64,
}

impl<'a> SimulationInstance<'a> {
    pub(crate) fn new(
        source: &'a dae::Dae,
        options: &'a SimOptions,
    ) -> Result<Self, SimulationDiagnosticError> {
        let start = rumoca_core::maybe_start_timer();
        let mut overrides = tunable_param_overrides(source, options)?;
        let choice = rumoca_phase_structural::bind_instance_parameters(source, |name| {
            overrides.get(name).copied()
        })
        .map_err(super::structure_report::structural_error)?;
        let bound = choice.map(|(bound, names)| {
            for name in names {
                overrides.remove(&name);
            }
            bound
        });
        Ok(Self {
            source,
            options,
            bound,
            overrides,
            binding_seconds: rumoca_core::maybe_elapsed_seconds(start),
        })
    }

    pub(crate) fn lower(
        &self,
        mut begin_stage: impl FnMut(&'static str),
    ) -> Result<
        (
            rumoca_phase_solve::LoweredSolveModel<'_>,
            BuildSimulationTimings,
        ),
        SimulationDiagnosticError,
    > {
        let (mut lowered, mut timings) =
            lower_correlated_for_simulation_with_stage_timing_and_param_overrides(
                self.bound.as_ref().unwrap_or(self.source),
                self.options,
                &self.overrides,
                &mut begin_stage,
            )?;
        timings.ir_solve_structural_dae_seconds += self.binding_seconds;
        timings.ir_solve_seconds += self.binding_seconds;
        begin_stage("sim_overrides");
        let start = rumoca_core::maybe_start_timer();
        // Verify all supplied values against the original parameter interface,
        // including the values issued in the instance's own declarations.
        apply_correlated_simulation_overrides(&mut lowered, self.source, self.options)?;
        timings.override_apply_seconds = rumoca_core::maybe_elapsed_seconds(start);
        Ok((lowered, timings))
    }
}
