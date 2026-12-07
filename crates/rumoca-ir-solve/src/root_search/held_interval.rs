//! Observations between two event boundaries while the importer holds its inputs.

use crate::{
    ContinuousStructuralArtifacts, LinearOp, LinearOpSliceKind, SolveAssertionLevel,
    SolveEventActionKind, SolveProblem, SolveVisitor,
};

impl SolveProblem {
    /// Once a direct algebraic refresh and history update have succeeded, an
    /// interval with no continuous degrees of freedom can have exactly the same
    /// observations at every interior point. The host must hold external inputs,
    /// and must invalidate that fact at every event or communication boundary.
    pub fn has_constant_interval_observations(
        &self,
        structural: &ContinuousStructuralArtifacts,
    ) -> bool {
        let system = &self.continuous;
        if self.solve_layout.state_scalar_count() != 0
            || !self.solve_layout.repeatable_parameter_history()
            || !self.events.delays.value_parameter_indices.is_empty()
            || !system.manifold_residual.is_empty()
            || !system.reduced_chart_set.is_empty()
            || self.events.actions.iter().any(|action| {
                matches!(
                    action.kind,
                    SolveEventActionKind::Warning | SolveEventActionKind::Print
                )
            })
            || self
                .direct_refresh_effects(system.refresh_owners.algebraic(), structural)
                .is_none()
        {
            return false;
        }
        let mut fixed = FixedCoordinate;
        fixed.visit_compute_block(&system.implicit_rhs).is_ok()
            && fixed.visit_compute_block(&system.derivative_rhs).is_ok()
            && fixed
                .visit_scalar_program_block(&self.events.root_conditions)
                .is_ok()
            && fixed
                .visit_scalar_program_block(&self.events.action_conditions)
                .is_ok()
            && fixed.visit_scalar_program_block(&self.discrete.rhs).is_ok()
            && fixed
                .visit_scalar_program_block(self.initialization.update_rhs())
                .is_ok()
    }
}

struct FixedCoordinate;

impl SolveVisitor for FixedCoordinate {
    type Error = ();

    fn visit_linear_op(&mut self, _: LinearOpSliceKind, _: usize, op: &LinearOp) -> Result<(), ()> {
        // Checked call owners can only read their explicit arguments, including
        // when reporting a fatal predicate. A warning can be observed on repeats.
        let repeatable = match op {
            LinearOp::PureCallObservation { site, .. } => site
                .value_site()
                .outputs()
                .iter()
                .all(|output| output.assertion_level() != Some(SolveAssertionLevel::Warning)),
            LinearOp::LoadTime { .. }
            | LinearOp::LoadSeed { .. }
            | LinearOp::LoadIndexedSeed { .. }
            | LinearOp::TensorLoad {
                seed_start: Some(_),
                ..
            }
            | LinearOp::TableBounds { .. }
            | LinearOp::TableLookup { .. }
            | LinearOp::TableLookupSlope { .. }
            | LinearOp::TableNextEvent { .. } => false,
            // The visitor checks every operation in each nested region.
            LinearOp::FunctionConditional { .. }
            | LinearOp::FunctionFold { .. }
            | LinearOp::GuardedFunctionFold { .. }
            | LinearOp::StoreOutputFunctionFold { .. } => true,
            other => crate::linear_op::program_effects::success_can_be_reused(
                std::slice::from_ref(other),
            ),
        };
        repeatable.then_some(()).ok_or(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{PreParamBinding, PreParamSource, ScalarProgramBlock, SolveModel};

    #[test]
    fn scan_can_span_a_held_input_but_must_find_an_interior_time_crossing() {
        let mut model = SolveModel::default();
        let problem = &mut model.problem;
        problem
            .solve_layout
            .pre_param_bindings
            .push(PreParamBinding {
                dest_p_index: 1,
                source: PreParamSource::P { index: 0 },
                clock_schedule: None,
            });
        let structural = &model.artifacts.continuous.structural;
        let span = rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name("held_input.mo"),
            0,
            1,
        )
        .require_provenance("interval observation test")
        .unwrap();
        let root = |load| {
            ScalarProgramBlock::with_source_span(
                vec![vec![load, LinearOp::StoreOutput { src: 0 }]],
                span,
            )
            .unwrap()
        };
        problem.events.root_conditions = root(LinearOp::LoadP { dst: 0, index: 0 });
        assert!(problem.has_constant_interval_observations(structural));
        problem.events.root_conditions = root(LinearOp::LoadTime { dst: 0 });
        assert!(!problem.has_constant_interval_observations(structural));
        problem.events.root_conditions = root(LinearOp::LoadP { dst: 0, index: 0 });
        problem.solve_layout.pre_param_bindings[0].source = PreParamSource::Y { index: 0 };
        assert!(!problem.has_constant_interval_observations(structural));
    }
}
