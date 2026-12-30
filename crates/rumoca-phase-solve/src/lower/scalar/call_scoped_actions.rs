//! Specialize function assertions at one exact call context.

use super::*;
use crate::lower::call_scoped_actions::{
    CallAssertionProjection, CollectedCallAssertion, CollectedCallAssertionProgram,
    CollectedCallAssertionRoot,
};

#[derive(Clone, Copy)]
pub(super) enum TypedCallInvocation<'dae> {
    Call {
        call: dae::ExprId<'dae>,
        function: dae::FunctionId<'dae>,
    },
    Expression(dae::ExprId<'dae>),
}

impl<'layout, 'dae> ScalarCompiler<'layout, 'dae> {
    /// Check the entire call graph before discarding the value. A registered
    /// pure body can only report assertions. Its arguments can raise their
    /// own assertions even when the callee never reads the corresponding input.
    pub(in crate::lower) fn schedule_discarded_call(
        &mut self,
        call: dae::ExprId<'dae>,
    ) -> Result<(), LowerError> {
        let node = self.node(call);
        let span = node.provenance().span();
        let dae::ExpressionOperation::Call {
            function,
            arguments,
            ..
        } = node.operation()
        else {
            return Err(LowerError::contract("event invocation lost its call", span));
        };
        let registered = self
            .layout
            .pure_calls
            .borrow_mut()
            .register_root(self.view, call)
            .map_err(|error| {
                let source = error.source_span().unwrap_or(span);
                error.into_lower_error(source)
            })?;
        self.layout
            .pure_calls
            .borrow_mut()
            .check_omitted_inputs(self.view, arguments, span)?;
        let invocation = TypedCallInvocation::Call { call, function };
        self.pack_assertion_invocation_inputs(invocation, span)?;
        self.schedule_typed_pure_call_assertions(invocation, &registered, span)
    }

    pub(in crate::lower) fn event_matrix_program(
        &mut self,
        call: dae::ExprId<'dae>,
        function: dae::FunctionView<'dae>,
        statements: &[dae::FunctionStatementView<'dae>],
        matrix: dae::ExprId<'dae>,
        span: Span,
    ) -> Result<solve::ScalarProgramBlock, LowerError> {
        let dae::ExpressionOperation::Call { arguments, .. } = self.node(call).operation() else {
            return Err(LowerError::contract(
                "matrix invocation lost its call",
                span,
            ));
        };
        self.layout
            .pure_calls
            .borrow_mut()
            .check_omitted_inputs(self.view, arguments, span)?;
        let invocation = TypedCallInvocation::Call {
            call,
            function: function.id(),
        };
        let input_starts = self.pack_assertion_invocation_inputs(invocation, span)?;
        let site = self
            .layout
            .pure_calls
            .borrow_mut()
            .register_matrix(self.view, function, statements, matrix, span)
            .map_err(|error| error.into_lower_error(span))?;
        let count = site.output_scalar_count().ok_or_else(|| {
            LowerError::unsupported("matrix exceeds the scalar output range", span)
        })?;
        let start = self.register_range(count, span)?;
        self.emit(solve::LinearOp::PureCall {
            dst_start: start,
            input_starts: input_starts.into_boxed_slice(),
            site,
        })?;
        self.emit(solve::LinearOp::StoreOutputRange {
            start,
            count,
            stride: 1,
        })?;
        solve::ScalarProgramBlock::with_program_spans(vec![self.finish_operations()?], vec![span])
            .map_err(|error| LowerError::contract(error.to_string(), span))
    }

    pub(super) fn schedule_typed_pure_call_assertions(
        &self,
        invocation: TypedCallInvocation<'dae>,
        registered: &crate::lower::typed_functions::RegisteredCall<'dae>,
        call_span: Span,
    ) -> Result<(), LowerError> {
        if registered.callee.assertions.is_empty() {
            return Ok(());
        }
        if self.typed_call_assertions_are_inert(invocation, registered, call_span)? {
            return Ok(());
        }
        let action_program =
            self.typed_pure_call_assertion_program(invocation, registered, call_span, false)?;
        let action_program = std::sync::Arc::<[solve::LinearOp]>::from(action_program);
        let root_program = (registered
            .callee
            .assertions
            .iter()
            .any(|assertion| self.typed_call_event_root_owned(assertion)))
        .then(|| self.typed_pure_call_assertion_program(invocation, registered, call_span, true))
        .transpose()?
        .map(std::sync::Arc::<[solve::LinearOp]>::from);
        for (output_offset, assertion) in registered.callee.assertions.iter().enumerate() {
            let projection = match invocation {
                TypedCallInvocation::Call { .. } => CallAssertionProjection {
                    owner: registered.callee.owner,
                    output_offset,
                },
                TypedCallInvocation::Expression(expression) => self
                    .layout
                    .pure_calls
                    .borrow()
                    .exact_assertion_projection(expression, output_offset)
                    .ok_or_else(|| {
                        LowerError::contract(
                            "typed expression lost its issued assertion projection",
                            call_span,
                        )
                    })?,
            };
            let root_output_offset = registered.callee.assertions[..output_offset]
                .iter()
                .filter(|assertion| self.typed_call_event_root_owned(assertion))
                .count();
            let message_owner = AssertionMessageOwner::Specialized {
                invocation,
                registered,
                assertion,
            };
            let message = match assertion.message {
                crate::lower::typed_functions::FunctionAssertionMessage::Expression(message) => {
                    self.assertion_message(&message_owner, message, call_span)?
                }
                source => solve::SolveEventMessage {
                    parts: vec![solve::SolveEventMessagePart::Text(
                        source.literal(self.view).ok_or_else(|| {
                            LowerError::contract(
                                "checked read has no canonical diagnostic",
                                call_span,
                            )
                        })?,
                    )],
                },
            };
            self.insert_assertion(
                root_program
                    .as_ref()
                    .filter(|_| self.typed_call_event_root_owned(assertion))
                    .map(|program| CollectedCallAssertionRoot::Shared {
                        owner: registered.callee.owner,
                        program: std::sync::Arc::clone(program),
                        output_offset: root_output_offset,
                    }),
                CollectedCallAssertionProgram::Shared {
                    owner: registered.callee.owner,
                    program: std::sync::Arc::clone(&action_program),
                    output_offset,
                },
                message,
                assertion.level,
                assertion.provenance,
                Some((
                    projection,
                    solve::SolveAssertionActionProjection::new(
                        registered.site.clone(),
                        assertion.predicate_output,
                    )
                    .ok_or_else(|| {
                        LowerError::contract("call assertion lost its issued predicate", call_span)
                    })?,
                )),
            )?;
        }
        Ok(())
    }

    fn typed_call_assertions_are_inert(
        &self,
        invocation: TypedCallInvocation<'dae>,
        registered: &crate::lower::typed_functions::RegisteredCall<'dae>,
        span: Span,
    ) -> Result<bool, LowerError> {
        // Only the Modelica Real boundary accepts every scalar bit pattern.
        // A scalar Integer or Boolean conversion may itself fail before entry.
        if registered.site.inputs().iter().any(|argument| {
            argument.element_type()
                != (solve::SolveScalarType::Real {
                    format: solve::SolveRealFormat::Binary64,
                })
        }) || !self
            .layout
            .pure_calls
            .borrow()
            .assertions_always_pass(&registered.site)
        {
            return Ok(false);
        }
        let mut compiler = self.fork_for_call_action();
        compiler.call_action_compilation = true;
        compiler.pack_assertion_invocation_inputs(invocation, span)?;
        // Discarding the observation must also preserve faults in evaluating
        // the actual arguments. Only checked direct reads and copies qualify.
        Ok(compiler.finish_operations()?.iter().all(|operation| {
            matches!(
                operation,
                solve::LinearOp::Const { .. }
                    | solve::LinearOp::LoadP { .. }
                    | solve::LinearOp::LoadY { .. }
                    | solve::LinearOp::Move { .. }
                    | solve::LinearOp::TensorLoad {
                        seed_start: None,
                        ..
                    }
            )
        }))
    }

    fn typed_pure_call_assertion_program(
        &self,
        invocation: TypedCallInvocation<'dae>,
        registered: &crate::lower::typed_functions::RegisteredCall<'dae>,
        span: Span,
        root: bool,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        let active =
            self.active_typed_call_assertion_program(invocation, registered, span, root)?;
        if self.activation_path.is_empty() && self.active_clock.is_none() {
            return Ok(active);
        }
        let output_count = registered
            .callee
            .assertions
            .iter()
            .filter(|assertion| !root || self.typed_call_event_root_owned(assertion))
            .count();
        let mut compiler = self.fork_for_call_action();
        let activation = compiler.activation(span)?;
        let condition = vec![
            solve::LinearOp::LoadFunctionConditionalCapture { dst: 0, index: 0 },
            solve::LinearOp::StoreOutput { src: 0 },
        ];
        let mut fallback = vec![solve::LinearOp::Const {
            dst: 0,
            value: if root { -1.0 } else { 0.0 },
        }];
        fallback.extend((0..output_count).map(|_| solve::LinearOp::StoreOutput { src: 0 }));
        let program = solve::FunctionConditionalProgram::checked(
            1,
            vec![1; output_count],
            [(condition, active)],
            fallback,
        )
        .map_err(|error| LowerError::contract(error.to_string(), span))?;
        let start = compiler.register_range(output_count, span)?;
        compiler.emit(solve::LinearOp::FunctionConditional {
            dst_start: start,
            capture_start: activation,
            program: std::sync::Arc::new(program),
        })?;
        compiler.emit(solve::LinearOp::StoreOutputRange {
            start,
            count: output_count,
            stride: 1,
        })?;
        compiler.finish_operations()
    }

    fn active_typed_call_assertion_program(
        &self,
        invocation: TypedCallInvocation<'dae>,
        registered: &crate::lower::typed_functions::RegisteredCall<'dae>,
        span: Span,
        root: bool,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        let mut compiler = self.fork_for_call_action();
        compiler.call_action_compilation = true;
        let input_starts = compiler.pack_assertion_invocation_inputs(invocation, span)?;
        let observation = solve::SolveAssertionObservationSite::new(registered.site.clone())
            .ok_or_else(|| LowerError::contract("assertion observation has no predicates", span))?;
        let start = compiler.register_range(observation.output_scalar_count(), span)?;
        let predicates = observation.predicate_outputs().to_vec();
        compiler.emit(solve::LinearOp::PureCallObservation {
            dst_start: start,
            input_starts: input_starts.into_boxed_slice(),
            site: observation,
        })?;
        for assertion in registered.callee.assertions.iter() {
            if root && !self.typed_call_event_root_owned(assertion) {
                continue;
            }
            let predicate_offset = predicates
                .iter()
                .position(|&output| output == assertion.predicate_output)
                .ok_or_else(|| {
                    LowerError::contract("assertion observation lost its issued predicate", span)
                })?;
            let predicate = u32::try_from(predicate_offset)
                .ok()
                .and_then(|offset| start.checked_add(offset))
                .ok_or_else(|| {
                    LowerError::contract("typed pure-call predicate register overflows", span)
                })?;
            let result = if root {
                let safe = compiler.constant(-1.0, span)?;
                let failed = compiler.constant(1.0, span)?;
                compiler.select(predicate, safe, failed, span)?
            } else {
                compiler.unary(dae::UnaryOperator::Not, predicate, span)?
            };
            compiler.emit(solve::LinearOp::StoreOutput { src: result })?;
        }
        compiler.finish_operations()
    }

    /// The input registers of one invocation, packed as its owner reads them.
    fn pack_assertion_invocation_inputs(
        &mut self,
        invocation: TypedCallInvocation<'dae>,
        span: Span,
    ) -> Result<Vec<solve::Reg>, LowerError> {
        match invocation {
            TypedCallInvocation::Call { call, function } => {
                let dae::ExpressionOperation::Call { arguments, .. } = self.node(call).operation()
                else {
                    return Err(LowerError::contract(
                        "typed pure-call assertion owner is not a call expression",
                        span,
                    ));
                };
                let definition = self.view.function(function).ok_or_else(|| {
                    LowerError::contract("assertion observation function does not resolve", span)
                })?;
                let arguments = arguments.iter().collect::<Vec<_>>();
                if arguments.len() != definition.parameter_types().len() {
                    return Err(LowerError::contract(
                        "assertion observation argument count changed",
                        span,
                    ));
                }
                let mut input_starts = Vec::new();
                for (argument, value_type) in arguments
                    .into_iter()
                    .zip(definition.parameter_types().iter())
                {
                    self.pack_typed_call_input_leaves(
                        argument,
                        value_type,
                        span,
                        &mut input_starts,
                    )?;
                }
                Ok(input_starts)
            }
            TypedCallInvocation::Expression(expression) => {
                let form = crate::lower::typed_functions::ExactExpressionForm::try_admit(
                    self.view, expression,
                )
                .map_err(|error| LowerError::contract(error.to_string(), span))?
                .ok_or_else(|| {
                    LowerError::contract("typed assertion lost its issued invocation", span)
                })?;
                form.input_readers()
                    .map(|reader| {
                        self.pack_typed_scalar_argument(
                            reader,
                            self.node(reader).value_type().scalar_type(),
                        )
                    })
                    .collect()
            }
        }
    }

    fn emit_assertion_invocation(
        &mut self,
        invocation: TypedCallInvocation<'dae>,
        span: Span,
    ) -> Result<
        (
            solve::Reg,
            crate::lower::typed_functions::RegisteredCall<'dae>,
        ),
        LowerError,
    > {
        let emitted = match invocation {
            TypedCallInvocation::Call { call, function } => {
                let dae::ExpressionOperation::Call { arguments, .. } = self.node(call).operation()
                else {
                    return Err(LowerError::contract(
                        "typed assertion invocation is not a call",
                        span,
                    ));
                };
                self.emit_typed_pure_call(call, function, arguments, span)?
            }
            TypedCallInvocation::Expression(expression) => {
                self.emit_exact_integer_expression(expression)?
            }
        };
        emitted
            .ok_or_else(|| LowerError::contract("typed assertion lost its issued invocation", span))
    }

    pub(in crate::lower) fn deferred_call_action_program<'recipe>(
        view: dae::DaeView<'dae>,
        layout: &'layout LoweredLayout<'dae>,
        recipes: impl IntoIterator<Item = &'recipe DeferredCallAssertion<'dae>>,
    ) -> Result<Vec<solve::LinearOp>, LowerError>
    where
        'dae: 'recipe,
    {
        let mut compiler = Self::new(view, layout, None);
        compiler.call_action_compilation = true;
        for recipe in recipes {
            compiler.domain_points = recipe.domain_points.clone();
            compiler.symbolic_domain_points = recipe.symbolic_domain_points.clone();
            compiler.function_arguments = recipe.function_arguments.clone();
            compiler.activation_path = recipe
                .activation_path
                .iter()
                .copied()
                .map(|guard| ActivationGuard {
                    definition_depth: 0,
                    register: None,
                    ..guard
                })
                .collect();
            compiler.active_clock = Some(recipe.active_clock);
            compiler.sampled_source = recipe.sampled_source;
            compiler.same_tick_definitions = recipe.current_definitions.clone();
            compiler.project_current_definitions = recipe.current_definitions.is_some();
            compiler.active_parameters = recipe.active_parameters.clone();
            compiler.active_call_assertions = recipe.active_call_assertions.clone();
            compiler.context_id = 0;
            compiler.context_stack.clear();
            let frame = recipe.function_arguments.last().ok_or_else(|| {
                LowerError::contract(
                    "deferred call assertion has no function context",
                    compiler.node(recipe.condition).provenance().span(),
                )
            })?;
            compiler.enter_context(ScalarContextFrame::Function {
                parent: 0,
                call: frame.call,
                function: frame.function,
                arguments: frame.arguments.clone(),
            });
            let span = compiler.node(recipe.condition).provenance().span();
            let safe = match recipe.fold {
                Some(fold) => {
                    compiler.function_fold_assertion_result(fold, recipe.condition, span)?
                }
                None => {
                    let activation = compiler.activation(span)?;
                    let condition = compiler.expression(recipe.condition, 0)?;
                    let inactive = compiler.unary(dae::UnaryOperator::Not, activation, span)?;
                    compiler.binary(dae::BinaryOperator::Or, inactive, condition, span)?
                }
            };
            let failed = compiler.unary(dae::UnaryOperator::Not, safe, span)?;
            compiler.emit(solve::LinearOp::StoreOutput { src: failed })?;
        }
        compiler.finish_operations()
    }

    pub(super) fn schedule_function_assertions(
        &self,
        statements: dae::FunctionStatements<'dae>,
        call_span: Span,
    ) -> Result<(), LowerError> {
        for statement in statements {
            self.schedule_function_statement_assertion(statement, call_span)?;
        }
        Ok(())
    }

    fn schedule_function_statement_assertion(
        &self,
        statement: dae::FunctionStatementView<'dae>,
        call_span: Span,
    ) -> Result<(), LowerError> {
        match statement {
            dae::FunctionStatementView::RequireAssigned { .. }
            | dae::FunctionStatementView::CarryAssigned { .. } => Ok(()),
            dae::FunctionStatementView::Conditional { conditional }
                if !has_conditional_check(conditional) =>
            {
                Ok(())
            }
            dae::FunctionStatementView::Conditional { conditional } => Err(
                LowerError::unsupported(SOURCE_ORDERED_CHECKS, conditional.declaration().span()),
            ),
            dae::FunctionStatementView::Assignment { .. }
            | dae::FunctionStatementView::AssignmentGroup { .. } => Ok(()),
            dae::FunctionStatementView::Procedure {
                function,
                provenance,
                ..
            } => Err(crate::CallLoweringError::unsupported_procedure(
                self.view,
                function,
                provenance.span(),
            )
            .into_lower_error(provenance.span())),
            dae::FunctionStatementView::Assertion {
                condition,
                message,
                level,
                provenance,
            } => self.collect_assertion(condition, message, level, provenance, call_span),
            dae::FunctionStatementView::For {
                fold, statements, ..
            } => self.schedule_asserting_fold(fold, statements, call_span),
        }
    }

    fn schedule_asserting_fold(
        &self,
        fold: dae::FunctionFoldId<'dae>,
        statements: dae::FunctionStatements<'dae>,
        call_span: Span,
    ) -> Result<(), LowerError> {
        if !has_check(statements.clone()) {
            return Ok(());
        }
        self.schedule_fold_assertions(fold, statements, call_span)
    }

    fn schedule_fold_assertions(
        &self,
        fold: dae::FunctionFoldId<'dae>,
        statements: dae::FunctionStatements<'dae>,
        call_span: Span,
    ) -> Result<(), LowerError> {
        for statement in statements {
            self.schedule_fold_statement_assertion(fold, statement, call_span)?;
        }
        Ok(())
    }

    fn schedule_fold_statement_assertion(
        &self,
        fold: dae::FunctionFoldId<'dae>,
        statement: dae::FunctionStatementView<'dae>,
        call_span: Span,
    ) -> Result<(), LowerError> {
        match statement {
            dae::FunctionStatementView::RequireAssigned { .. }
            | dae::FunctionStatementView::CarryAssigned { .. } => Ok(()),
            dae::FunctionStatementView::Conditional { conditional }
                if !has_conditional_check(conditional) =>
            {
                Ok(())
            }
            dae::FunctionStatementView::Conditional { conditional } => Err(
                LowerError::unsupported(SOURCE_ORDERED_CHECKS, conditional.declaration().span()),
            ),
            dae::FunctionStatementView::Assignment { .. }
            | dae::FunctionStatementView::AssignmentGroup { .. } => Ok(()),
            dae::FunctionStatementView::Procedure {
                function,
                provenance,
                ..
            } => Err(crate::CallLoweringError::unsupported_procedure(
                self.view,
                function,
                provenance.span(),
            )
            .into_lower_error(provenance.span())),
            dae::FunctionStatementView::Assertion {
                condition,
                message,
                level,
                provenance,
            } => {
                self.collect_fold_assertion(fold, condition, message, level, provenance, call_span)
            }
            dae::FunctionStatementView::For { statements, .. } if has_check(statements.clone()) => {
                Err(LowerError::non_computable(
                    "nested loop-carried function assertions do not yet have an exact Solve schedule",
                    call_span,
                ))
            }
            dae::FunctionStatementView::For { .. } => Ok(()),
        }
    }

    fn collect_assertion(
        &self,
        condition: dae::ExprId<'dae>,
        message: dae::ExprId<'dae>,
        level: dae::AssertionLevel,
        provenance: dae::DaeProvenance,
        call_span: Span,
    ) -> Result<(), LowerError> {
        let message =
            self.assertion_message(&AssertionMessageOwner::TextOnly, message, call_span)?;
        let root_program = self
            .event_root_owned(level)
            .then(|| self.assertion_root_program(condition, call_span))
            .transpose()?
            .map(CollectedCallAssertionRoot::Ready);
        let action_program = self.call_assertion_action(condition, None, call_span)?;
        self.insert_assertion(
            root_program,
            action_program,
            message,
            level,
            provenance,
            None,
        )
    }

    fn collect_fold_assertion(
        &self,
        fold: dae::FunctionFoldId<'dae>,
        condition: dae::ExprId<'dae>,
        message: dae::ExprId<'dae>,
        level: dae::AssertionLevel,
        provenance: dae::DaeProvenance,
        call_span: Span,
    ) -> Result<(), LowerError> {
        let message =
            self.assertion_message(&AssertionMessageOwner::TextOnly, message, call_span)?;
        let root_program = self
            .event_root_owned(level)
            .then(|| self.fold_assertion_root_program(fold, condition, call_span))
            .transpose()?
            .map(CollectedCallAssertionRoot::Ready);
        let action_program = self.call_assertion_action(condition, Some(fold), call_span)?;
        self.insert_assertion(
            root_program,
            action_program,
            message,
            level,
            provenance,
            None,
        )
    }

    fn insert_assertion(
        &self,
        root_program: Option<CollectedCallAssertionRoot>,
        action_program: CollectedCallAssertionProgram<'dae>,
        message: solve::SolveEventMessage,
        level: dae::AssertionLevel,
        provenance: dae::DaeProvenance,
        projection: Option<(
            CallAssertionProjection,
            solve::SolveAssertionActionProjection,
        )>,
    ) -> Result<(), LowerError> {
        let (projection, assertion_projection) = match projection {
            Some((projection, assertion_projection)) => {
                (Some(projection), Some(assertion_projection))
            }
            None => (None, None),
        };
        self.layout
            .call_scoped_actions
            .borrow_mut()
            .insert(CollectedCallAssertion {
                root_program,
                action_program,
                action: solve::SolveEventAction {
                    kind: action_kind(level),
                    message,
                    span: provenance.span(),
                    origin: provenance.origin().to_string(),
                    clock_owner: None,
                    assertion_projection,
                },
                clock_index: self.active_clock.map(|clock| clock.index() as usize),
                projection,
            });
        Ok(())
    }

    fn assertion_root_program(
        &self,
        condition: dae::ExprId<'dae>,
        span: Span,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        let mut compiler = self.fork_for_call_action();
        let activation = compiler.activation(span)?;
        let condition = compiler.expression(condition, 0)?;
        let safe = compiler.constant(-1.0, span)?;
        let failed = compiler.constant(1.0, span)?;
        let active_indicator = compiler.select(condition, safe, failed, span)?;
        let root = compiler.select(activation, active_indicator, safe, span)?;
        compiler.emit(solve::LinearOp::StoreOutput { src: root })?;
        compiler.finish_operations()
    }

    fn assertion_action_program(
        &self,
        condition: dae::ExprId<'dae>,
        span: Span,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        if self.under_unclocked_when_activation() {
            return self.activated_assertion_action_program(condition, span);
        }
        let mut compiler = self.fork_for_call_action();
        let activation = compiler.activation(span)?;
        let condition = compiler.expression(condition, 0)?;
        let failed = compiler.unary(dae::UnaryOperator::Not, condition, span)?;
        let active_failure = compiler.binary(dae::BinaryOperator::And, activation, failed, span)?;
        compiler.emit(solve::LinearOp::StoreOutput {
            src: active_failure,
        })?;
        compiler.finish_operations()
    }

    /// Under a `when` activation the callee's condition is evaluated only in a
    /// region entered on that activation, so a condition such as
    /// `table[i] > 0` that is valid only once the body runs cannot fault while
    /// the body is inactive (MLS 3.7 §8.5, §11.2.7), as for a retained call.
    fn activated_assertion_action_program(
        &self,
        condition: dae::ExprId<'dae>,
        span: Span,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        let mut active = self.fork_for_call_action();
        let condition = active.expression(condition, 0)?;
        let failed = active.unary(dae::UnaryOperator::Not, condition, span)?;
        active.emit(solve::LinearOp::StoreOutput { src: failed })?;
        let active = active.finish_operations()?;
        let mut compiler = self.fork_for_call_action();
        let activation = compiler.activation(span)?;
        let gate = vec![
            solve::LinearOp::LoadFunctionConditionalCapture { dst: 0, index: 0 },
            solve::LinearOp::StoreOutput { src: 0 },
        ];
        let fallback = vec![
            solve::LinearOp::Const { dst: 0, value: 0.0 },
            solve::LinearOp::StoreOutput { src: 0 },
        ];
        let program =
            solve::FunctionConditionalProgram::checked(1, vec![1], [(gate, active)], fallback)
                .map_err(|error| LowerError::contract(error.to_string(), span))?;
        let start = compiler.register_range(1, span)?;
        compiler.emit(solve::LinearOp::FunctionConditional {
            dst_start: start,
            capture_start: activation,
            program: std::sync::Arc::new(program),
        })?;
        compiler.emit(solve::LinearOp::StoreOutput { src: start })?;
        compiler.finish_operations()
    }

    fn call_assertion_action(
        &self,
        condition: dae::ExprId<'dae>,
        fold: Option<dae::FunctionFoldId<'dae>>,
        span: Span,
    ) -> Result<CollectedCallAssertionProgram<'dae>, LowerError> {
        if self.active_clock.is_some()
            && self.derivative_definitions.is_none()
            && self.parameter_substitutions.is_none()
        {
            return Ok(CollectedCallAssertionProgram::Deferred(
                self.deferred_call_assertion(condition, fold),
            ));
        }
        let program = match fold {
            Some(fold) => self.fold_assertion_action_program(fold, condition, span)?,
            None => self.assertion_action_program(condition, span)?,
        };
        Ok(CollectedCallAssertionProgram::Ready(program))
    }

    fn deferred_call_assertion(
        &self,
        condition: dae::ExprId<'dae>,
        fold: Option<dae::FunctionFoldId<'dae>>,
    ) -> DeferredCallAssertion<'dae> {
        let symbolic_domain_points = self
            .symbolic_domain_points
            .iter()
            .filter(|(domain, _)| self.call_assertion_references_domain(condition, *domain))
            .cloned()
            .collect();
        DeferredCallAssertion {
            condition,
            fold,
            domain_points: self.domain_points.clone(),
            symbolic_domain_points,
            function_arguments: self.function_arguments.clone(),
            activation_path: self.activation_path.clone(),
            active_clock: self
                .active_clock
                .expect("deferred call assertions are clock-owned"),
            sampled_source: self.sampled_source,
            current_definitions: self
                .project_current_definitions
                .then(|| self.same_tick_definitions.clone())
                .flatten(),
            active_parameters: self.active_parameters.clone(),
            active_call_assertions: self.active_call_assertions.clone(),
        }
    }

    /// Whether one call-specialized assertion reads a compact-domain binder.
    ///
    /// Enclosing fold-update registers are allocation artifacts unless the
    /// assertion condition, an activation guard, or one of its bound call
    /// arguments can actually reach that domain. Capturing unrelated domains
    /// makes one semantic assertion acquire a new owner for every tensor
    /// projection and also leaks update-local registers into a later program.
    fn call_assertion_references_domain(
        &self,
        condition: dae::ExprId<'dae>,
        domain: dae::DomainId<'dae>,
    ) -> bool {
        std::iter::once(condition)
            .chain(
                self.function_arguments
                    .iter()
                    .flat_map(|frame| frame.arguments.iter().copied()),
            )
            .any(|root| self.expression_references_domain(root, domain))
            || self
                .activation_path
                .iter()
                .any(|guard| self.activation_condition_references_domain(guard.condition, domain))
    }

    // SPEC_0021: Exception - exhaustive graph walk over every condition operation variant.
    #[allow(clippy::excessive_nesting)]
    fn activation_condition_references_domain(
        &self,
        owner: ActivationCondition<'dae>,
        domain: dae::DomainId<'dae>,
    ) -> bool {
        match owner {
            ActivationCondition::Expression(expression) => {
                self.expression_references_domain(expression, domain)
            }
            ActivationCondition::GuardedAssignment { trigger, guard, .. } => {
                let mut pending = vec![trigger, guard];
                let mut visited = HashSet::new();
                while let Some(condition) = pending.pop() {
                    if !visited.insert(condition) {
                        continue;
                    }
                    let operation = self
                        .view
                        .condition(condition)
                        .expect("checked activation condition resolves")
                        .operation();
                    match operation {
                        dae::ConditionOperation::Relation(relation) => {
                            let expression = self
                                .view
                                .relation(relation)
                                .expect("checked activation relation resolves")
                                .expression();
                            if self.expression_references_domain(expression, domain) {
                                return true;
                            }
                        }
                        dae::ConditionOperation::Discrete(expression) => {
                            if self.expression_references_domain(expression, domain) {
                                return true;
                            }
                        }
                        dae::ConditionOperation::Not(operand) => pending.push(operand),
                        dae::ConditionOperation::And(lhs, rhs)
                        | dae::ConditionOperation::Or(lhs, rhs)
                        | dae::ConditionOperation::AnyRise(lhs, rhs) => {
                            pending.push(lhs);
                            pending.push(rhs);
                        }
                        dae::ConditionOperation::Initial
                        | dae::ConditionOperation::Always
                        | dae::ConditionOperation::Clock(_) => {}
                    }
                }
                false
            }
        }
    }

    fn expression_references_domain(
        &self,
        root: dae::ExprId<'dae>,
        domain: dae::DomainId<'dae>,
    ) -> bool {
        let mut referenced = false;
        dae::for_each_expression(self.view, root, |_, expression| {
            referenced |= match expression.operation() {
                dae::ExpressionOperation::Coordinate(dae::CoordinateView::Binder(binder)) => {
                    binder.domain() == domain
                }
                dae::ExpressionOperation::FunctionFoldParameter { fold, .. }
                | dae::ExpressionOperation::FunctionFoldOutput { fold, .. } => self
                    .view
                    .function_fold(fold)
                    .is_some_and(|fold| fold.domain() == domain),
                _ => false,
            };
        });
        referenced
    }

    fn fold_assertion_root_program(
        &self,
        fold: dae::FunctionFoldId<'dae>,
        condition: dae::ExprId<'dae>,
        span: Span,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        let mut compiler = self.fork_for_call_action();
        let condition = compiler.function_fold_assertion_result(fold, condition, span)?;
        let safe = compiler.constant(-1.0, span)?;
        let failed = compiler.constant(1.0, span)?;
        let root = compiler.select(condition, safe, failed, span)?;
        compiler.emit(solve::LinearOp::StoreOutput { src: root })?;
        compiler.finish_operations()
    }

    fn fold_assertion_action_program(
        &self,
        fold: dae::FunctionFoldId<'dae>,
        condition: dae::ExprId<'dae>,
        span: Span,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        let mut compiler = self.fork_for_call_action();
        let condition = compiler.function_fold_assertion_result(fold, condition, span)?;
        let failed = compiler.unary(dae::UnaryOperator::Not, condition, span)?;
        compiler.emit(solve::LinearOp::StoreOutput { src: failed })?;
        compiler.finish_operations()
    }

    pub(super) fn activation(&mut self, span: Span) -> Result<solve::Reg, LowerError> {
        self.materialize_activation_guards(span)?;
        let guards = self.activation_path.clone();
        self.activation_from_guards(&guards, true, span)
    }

    pub(super) fn fold_activation(&mut self, span: Span) -> Result<solve::Reg, LowerError> {
        self.materialize_activation_guards(span)?;
        let guards = self.activation_path[self.fold_guard_base..].to_vec();
        self.activation_from_guards(&guards, self.fold_guard_base == 0, span)
    }

    /// Materialize each branch condition under exactly its strict outer prefix.
    /// A deferred call-action compiler cannot reuse the original registers. A
    /// guard must not guard its own definition, but erasing the prefix would
    /// eagerly execute expensive or failing work from an inactive outer arm.
    fn materialize_activation_guards(&mut self, span: Span) -> Result<(), LowerError> {
        if self
            .activation_path
            .iter()
            .all(|guard| guard.register.is_some())
        {
            return Ok(());
        }
        for index in 0..self.activation_path.len() {
            if self.activation_path[index].register.is_some() {
                continue;
            }
            let guard = self.activation_path[index];
            if guard.definition_depth > self.active_definitions.len() {
                return Err(LowerError::contract(
                    "activation lost its enclosing definitions",
                    span,
                ));
            }
            let full_path = std::mem::take(&mut self.activation_path);
            let frame_activation_bases: Vec<_> = self
                .function_arguments
                .iter()
                .map(|frame| frame.activation_base)
                .collect();
            for frame in &mut self.function_arguments {
                // The deferred guard is compiled in its strict outer prefix.
                // A call frame opened inside a later guard cannot retain an
                // activation boundary beyond that temporarily visible prefix.
                frame.activation_base = frame.activation_base.min(index);
            }
            self.activation_path.extend_from_slice(&full_path[..index]);
            // A deferred condition may itself use a value being projected in its arm.
            // Only definitions enclosing the condition belong to its dependency path.
            let arm = self.active_definitions.split_off(guard.definition_depth);
            let result = self.materialize_activation_condition(guard.condition, span);
            self.active_definitions.extend(arm);
            self.activation_path = full_path;
            debug_assert_eq!(
                self.function_arguments.len(),
                frame_activation_bases.len(),
                "guard lowering preserves the checked function-frame stack"
            );
            for (frame, activation_base) in self
                .function_arguments
                .iter_mut()
                .zip(frame_activation_bases)
            {
                frame.activation_base = activation_base;
            }
            self.activation_path[index].register = Some(result?);
        }
        Ok(())
    }

    fn activation_from_guards(
        &mut self,
        guards: &[ActivationGuard<'dae>],
        include_clock: bool,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let mut activation = self.constant(1.0, span)?;
        if include_clock && let Some(clock) = self.active_clock {
            let parameter = self
                .layout
                .clock_activations
                .get(clock.index() as usize)
                .copied()
                .ok_or_else(|| {
                    LowerError::contract("clock-owned assertion has no activation parameter", span)
                })?;
            let clock_active = self.load_slot(solve::scalar_slot_p(parameter), span)?;
            activation = self.binary(dae::BinaryOperator::And, activation, clock_active, span)?;
        }
        for guard in guards.iter().copied() {
            let mut value = match guard.register {
                Some(register) => register,
                None => self.materialize_activation_condition(guard.condition, span)?,
            };
            if !guard.expected {
                value = self.unary(dae::UnaryOperator::Not, value, span)?;
            }
            activation = self.binary(dae::BinaryOperator::And, activation, value, span)?;
        }
        Ok(activation)
    }

    fn fork_for_call_action(&self) -> Self {
        let mut compiler = Self::new(self.view, self.layout, None);
        compiler.domain_points = self.domain_points.clone();
        compiler.symbolic_domain_points = self.symbolic_domain_points.clone();
        compiler.function_arguments = self.function_arguments.clone();
        compiler.active_clock = self.active_clock;
        compiler.sampled_source = self.sampled_source;
        compiler.inherit_definitions(self);
        compiler.parameter_substitutions = self.parameter_substitutions;
        compiler.active_parameters = self.active_parameters.clone();
        compiler.activation_path = self
            .activation_path
            .iter()
            .copied()
            .map(|guard| ActivationGuard {
                register: None,
                ..guard
            })
            .collect();
        compiler.active_call_assertions = self.active_call_assertions.clone();
        compiler.call_action_compilation = true;
        compiler.suppress_function_assertions = self.suppress_function_assertions;
        compiler
    }

    fn assertion_message(
        &self,
        owner: &AssertionMessageOwner<'_, 'dae>,
        message: dae::ExprId<'dae>,
        call_span: Span,
    ) -> Result<solve::SolveEventMessage, LowerError> {
        let mut parts = Vec::new();
        self.push_assertion_message_parts(owner, message, call_span, &mut parts)?;
        Ok(solve::SolveEventMessage { parts })
    }

    fn push_assertion_message_parts(
        &self,
        owner: &AssertionMessageOwner<'_, 'dae>,
        message: dae::ExprId<'dae>,
        call_span: Span,
        parts: &mut Vec<solve::SolveEventMessagePart>,
    ) -> Result<(), LowerError> {
        let node = self.node(message);
        match node.operation() {
            dae::ExpressionOperation::Literal(dae::DaeLiteral::String(text)) => {
                parts.push(solve::SolveEventMessagePart::Text(text.clone()));
                Ok(())
            }
            dae::ExpressionOperation::Binary {
                operator: dae::BinaryOperator::Add,
                lhs,
                rhs,
            } if node.value_type().scalar_type() == dae::ScalarType::String => {
                self.push_assertion_message_parts(owner, lhs, call_span, parts)?;
                self.push_assertion_message_parts(owner, rhs, call_span, parts)
            }
            dae::ExpressionOperation::StringConversion { value, format, .. } => {
                parts.push(self.assertion_message_conversion(owner, value, format, call_span)?);
                Ok(())
            }
            dae::ExpressionOperation::Coordinate(
                dae::CoordinateView::FunctionParameter(_) | dae::CoordinateView::Parameter(_),
            ) if node.value_type().scalar_type() == dae::ScalarType::String => {
                let value = self.assertion_text(owner, message, node.provenance().span())?;
                parts.push(solve::SolveEventMessagePart::Text(value));
                Ok(())
            }
            _ => Err(crate::lower::message_text::unsupported(
                self.view,
                node,
                "a function-assertion message requires String literals, concatenation, or checked String conversions",
            )),
        }
    }

    fn assertion_text(
        &self,
        owner: &AssertionMessageOwner<'_, 'dae>,
        message: dae::ExprId<'dae>,
        span: Span,
    ) -> Result<String, LowerError> {
        let mut frames = Vec::new();
        if let AssertionMessageOwner::Specialized {
            assertion,
            invocation,
            ..
        } = owner
        {
            frames.extend_from_slice(assertion.text_calls.as_deref().unwrap_or_default());
            if let TypedCallInvocation::Call { call, .. } = invocation {
                frames.push(*call);
            }
        }
        frames.extend(self.function_arguments.iter().rev().map(|frame| frame.call));
        crate::lower::message_text::resolve(self.view, message, &frames).ok_or_else(|| {
            LowerError::unsupported(
                "a String input in a function assertion needs statically known text",
                span,
            )
        })
    }

    fn assertion_message_conversion(
        &self,
        owner: &AssertionMessageOwner<'_, 'dae>,
        value: dae::ExprId<'dae>,
        format: dae::StringConversionFormatView<'dae>,
        call_span: Span,
    ) -> Result<solve::SolveEventMessagePart, LowerError> {
        let source = self.assertion_message_source(value)?;
        let value = self.assertion_message_value_program(owner, value, call_span)?;
        let format = self.assertion_message_format(owner, format, call_span)?;
        Ok(solve::SolveEventMessagePart::Conversion {
            value,
            source,
            format,
        })
    }

    fn assertion_message_source(
        &self,
        value: dae::ExprId<'dae>,
    ) -> Result<solve::SolveStringConversionSource, LowerError> {
        let node = self.node(value);
        match node.value_type().scalar_type() {
            dae::ScalarType::Real => Ok(solve::SolveStringConversionSource::Real),
            dae::ScalarType::Integer => Ok(solve::SolveStringConversionSource::Integer),
            dae::ScalarType::Boolean => Ok(solve::SolveStringConversionSource::Boolean),
            dae::ScalarType::Enumeration | dae::ScalarType::String | dae::ScalarType::Record => {
                Err(LowerError::unsupported(
                    "a function-assertion message converts only Real, Integer, and Boolean values",
                    node.provenance().span(),
                ))
            }
        }
    }

    fn assertion_message_format(
        &self,
        owner: &AssertionMessageOwner<'_, 'dae>,
        format: dae::StringConversionFormatView<'dae>,
        call_span: Span,
    ) -> Result<solve::SolveStringConversionFormat, LowerError> {
        match format {
            dae::StringConversionFormatView::Options {
                minimum_length,
                left_justified,
                significant_digits,
            } => Ok(solve::SolveStringConversionFormat::Options {
                minimum_length: self.assertion_message_option(owner, minimum_length, call_span)?,
                left_justified: self.assertion_message_option(owner, left_justified, call_span)?,
                significant_digits: self.assertion_message_option(
                    owner,
                    significant_digits,
                    call_span,
                )?,
            }),
            dae::StringConversionFormatView::Format { value } => Err(LowerError::unsupported(
                "an explicit String format is not representable in a function-assertion message",
                self.node(value).provenance().span(),
            )),
        }
    }

    fn assertion_message_option(
        &self,
        owner: &AssertionMessageOwner<'_, 'dae>,
        value: Option<dae::ExprId<'dae>>,
        call_span: Span,
    ) -> Result<Option<Vec<solve::LinearOp>>, LowerError> {
        value
            .map(|value| self.assertion_message_value_program(owner, value, call_span))
            .transpose()
    }

    /// One standalone program for a converted assertion-message value.
    ///
    /// Evaluators run it only while rendering an action that already fired, so
    /// the value stays inside that failure and no nested effect is scheduled as
    /// an unconditional call-scoped row.
    fn assertion_message_value_program(
        &self,
        owner: &AssertionMessageOwner<'_, 'dae>,
        value: dae::ExprId<'dae>,
        call_span: Span,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        match owner {
            AssertionMessageOwner::TextOnly => Err(LowerError::unsupported(
                "a function assertion without a call-specialized schedule renders only literal message text",
                self.node(value).provenance().span(),
            )),
            AssertionMessageOwner::Specialized {
                invocation,
                registered,
                assertion,
            } => self.specialized_message_value_program(
                *invocation,
                registered,
                assertion,
                value,
                call_span,
            ),
        }
    }

    /// SOLVE-C25: a converted message value projects the same shared pure-call
    /// owner the root and action projections consume. The owner publishes each
    /// value the declaring function's frame converts as one message-value
    /// output, so a nested callee's locals and arguments render exactly as that
    /// frame evaluated them.
    fn specialized_message_value_program(
        &self,
        invocation: TypedCallInvocation<'dae>,
        registered: &crate::lower::typed_functions::RegisteredCall<'dae>,
        assertion: &crate::lower::typed_functions::RegisteredAssertion<'dae>,
        value: dae::ExprId<'dae>,
        span: Span,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        let mut compiler = self.fork_for_call_action();
        compiler.call_action_compilation = true;
        let (start, replayed) = compiler.emit_assertion_invocation(invocation, span)?;
        if replayed.callee.owner != registered.callee.owner || replayed.site != registered.site {
            return Err(LowerError::contract(
                "typed pure-call assertion message changed its issued owner",
                span,
            ));
        }
        let register = compiler.specialized_message_register(start, &replayed, assertion, value)?;
        compiler.emit(solve::LinearOp::StoreOutput { src: register })?;
        compiler.finish_operations()
    }

    fn specialized_message_register(
        &mut self,
        start: solve::Reg,
        replayed: &crate::lower::typed_functions::RegisteredCall<'dae>,
        assertion: &crate::lower::typed_functions::RegisteredAssertion<'dae>,
        value: dae::ExprId<'dae>,
    ) -> Result<solve::Reg, LowerError> {
        let node = self.node(value);
        let span = node.provenance().span();
        let output = assertion
            .message_values
            .iter()
            .find_map(|&(candidate, output)| (candidate == value).then_some(output))
            .ok_or_else(|| {
                LowerError::unsupported(
                    "a call-specialized assertion message has no issued capture for this value",
                    span,
                )
            })?;
        let offset = replayed.site.outputs()[..output]
            .iter()
            .try_fold(0usize, |count, output| {
                count.checked_add(output.value_type().scalar_count() as usize)
            })
            .and_then(|offset| u32::try_from(offset).ok())
            .and_then(|offset| start.checked_add(offset))
            .ok_or_else(|| {
                LowerError::contract(
                    "call-specialized assertion message register overflows",
                    span,
                )
            })?;
        Ok(offset)
    }
}

/// Evaluation owner a function-assertion message renders against.
enum AssertionMessageOwner<'call, 'dae> {
    /// The shared pure-call owner named by SOLVE-C25.
    Specialized {
        invocation: TypedCallInvocation<'dae>,
        registered: &'call crate::lower::typed_functions::RegisteredCall<'dae>,
        assertion: &'call crate::lower::typed_functions::RegisteredAssertion<'dae>,
    },
    /// No call-specialized owner exists, so no converted value is projectable.
    TextOnly,
}

/// A check under a source-ordered conditional belongs to the typed call owner
/// (SOLVE-C25, SOLVE-C93); a scalar row cannot carry it.
const SOURCE_ORDERED_CHECKS: &str = "a scalar row cannot carry a check under a source-ordered conditional; the typed call owner schedules it";

fn has_conditional_check(conditional: dae::FunctionConditionalBodyView<'_>) -> bool {
    conditional
        .branches()
        .chain(std::iter::once(conditional.fallback()))
        .any(|branch| has_check(branch.statements()))
}

fn has_check(statements: dae::FunctionStatements<'_>) -> bool {
    statements.into_iter().any(|statement| match statement {
        dae::FunctionStatementView::Assignment { .. }
        | dae::FunctionStatementView::AssignmentGroup { .. } => false,
        dae::FunctionStatementView::Procedure { .. }
        | dae::FunctionStatementView::Assertion { .. }
        | dae::FunctionStatementView::RequireAssigned { .. }
        | dae::FunctionStatementView::CarryAssigned { .. } => true,
        dae::FunctionStatementView::Conditional { conditional } => {
            has_conditional_check(conditional)
        }
        dae::FunctionStatementView::For { statements, .. } => has_check(statements),
    })
}

impl ScalarCompiler<'_, '_> {
    fn typed_call_event_root_owned(
        &self,
        assertion: &crate::lower::typed_functions::RegisteredAssertion<'_>,
    ) -> bool {
        self.event_root_owned(assertion.level)
    }

    /// Whether an assertion at `level` owns an event root here.
    ///
    /// An error-level assertion outside a clock partition is checked at its
    /// crossing. A warning-level assertion "shall have no influence on the
    /// behavior of the model", so evaluating it never triggers an event
    /// (MLS §8.3.7): it owns no root anywhere. The stateless native product has
    /// no solver to localize a crossing, so its assertions own no root either.
    /// Nor does an assertion reached under an unclocked `when` activation: a
    /// `when` body runs only at its event (MLS 3.7 §8.5, §11.2.7), so its
    /// relations are not crossing functions.
    fn event_root_owned(&self, level: dae::AssertionLevel) -> bool {
        self.layout.assertion_roots == crate::layout::AssertionRoots::Event
            && level == dae::AssertionLevel::Error
            && self.active_clock.is_none()
            && !self.under_unclocked_when_activation()
    }

    /// Whether this compiler lowers under an unclocked `when` activation.
    fn under_unclocked_when_activation(&self) -> bool {
        self.activation_path.iter().any(|guard| {
            matches!(
                guard.condition,
                ActivationCondition::GuardedAssignment { clock: None, .. }
            )
        })
    }
}

/// The Solve action kind of an assertion at `level`.
pub(in crate::lower) fn action_kind(level: dae::AssertionLevel) -> solve::SolveEventActionKind {
    match level {
        dae::AssertionLevel::Error => solve::SolveEventActionKind::Assert,
        dae::AssertionLevel::Warning => solve::SolveEventActionKind::Warning,
    }
}

#[cfg(test)]
mod tests;
