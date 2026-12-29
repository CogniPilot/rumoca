//! MLS §8.6 relation truth and when activation during initialization.

use super::*;

impl<'layout, 'dae> ScalarCompiler<'layout, 'dae> {
    pub(super) fn initialization_relation(
        &mut self,
        expression: dae::ExprId<'dae>,
        scalar: usize,
        memory: usize,
    ) -> Result<solve::Reg, LowerError> {
        if let Some(register) = self.cached_dominating_expression(expression, scalar) {
            return Ok(register);
        }
        let span = self.node(expression).provenance().span();
        let captures = self
            .symbolic_domain_points
            .iter()
            .flat_map(|(_, registers)| registers.iter().copied())
            .collect::<Vec<_>>();
        let mut selected = self.selected_arm_region(&[], span)?;
        let value = selected.with_relation_observation(|compiler| {
            compiler.unbuffered_expression(expression, scalar)
        })?;
        selected.emit(solve::LinearOp::StoreOutput { src: value })?;
        // The literal relation is evaluated only during initialization. In
        // transient mode even a faulting operand must remain unevaluated until
        // its root observation, exactly as with the original memory read.
        let value =
            self.initial_or_memory(selected.finish_operations()?, memory, captures, span)?;
        self.expression_cache
            .insert((self.context_id, expression, scalar), value);
        Ok(value)
    }

    /// A when cannot rise during initialization. Afterward its settled
    /// condition memory alone decides whether a high level is a new edge.
    pub(super) fn when_edge_blocked(
        &mut self,
        memory: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let held = vec![
            solve::LinearOp::Const { dst: 0, value: 1.0 },
            solve::LinearOp::StoreOutput { src: 0 },
        ];
        self.initial_or_memory(held, memory, Vec::new(), span)
    }

    fn initial_or_memory(
        &mut self,
        during_initialization: Vec<solve::LinearOp>,
        memory: usize,
        captures: Vec<solve::Reg>,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let initial = self
            .layout
            .solve_layout
            .initial_event_parameter_index
            .ok_or_else(|| {
                LowerError::contract("buffered activation has no initialization mode", span)
            })?;
        let program = solve::FunctionConditionalProgram::checked(
            captures.len(),
            vec![1],
            vec![(parameter_program(initial), during_initialization)],
            parameter_program(memory),
        )
        .map_err(|error| {
            LowerError::contract(
                format!("initialization memory read proof failed: {error}"),
                span,
            )
        })?;
        self.emit_conditional_program(captures, program, span)
    }
}

fn parameter_program(index: usize) -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadP { dst: 0, index },
        solve::LinearOp::StoreOutput { src: 0 },
    ]
}
