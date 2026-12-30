//! Source-positioned checks and failed-only message captures.

use super::total_conditionals;
use super::*;
use crate::lower::dae_faults::{DaeFaults, FaultMemo};

/// The error-level predicates before a statement of one statement list. Their
/// conjunction is built only when a statement that can fault needs it.
#[derive(Default)]
pub(super) struct AssertionGate<'program> {
    predicates: Vec<solve::ProgramRegister<'program>>,
    conjunction: Option<solve::ProgramRegister<'program>>,
}

/// A binder proved to stay within its array needs no additional capture.
pub(super) fn needs_index_guard<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
    node: dae::ExpressionView<'dae>,
) -> bool {
    !DaeFaults::new(view, &[])
        .own_class(expression, node)
        .0
        .is_prunable()
}

impl<'program, 'dae> ExpressionLowerer<'_, 'program, 'dae> {
    /// MLS 3.7 §§10.5, 11.2.6. Evaluate the base and indices before the
    /// bounds assertion. The failed path has no value to read from the
    /// leafless operand. Supply the same neutral leaves used after assert
    /// failure below, so derivative and message evaluation stay defined.
    pub(super) fn empty_index(
        &mut self,
        slot: usize,
        value_type: dae::ValueTypeId<'dae>,
        base: dae::ExprId<'dae>,
        subscripts: dae::SubscriptsView<'dae>,
        provenance: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        self.expression(base)?;
        for subscript in subscripts.iter() {
            if let dae::SubscriptView::Index { expression, .. }
            | dae::SubscriptView::Slice { expression, .. } = subscript
            {
                self.expression(expression)?;
            }
        }
        let declaration = self
            .direct_assertions
            .get(slot)
            .filter(|d| matches!(d.message, FunctionAssertionMessage::EmptyIndex))
            .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance })?;
        let assertion = self
            .builder
            .assertion_output(declaration.predicate_output, provenance)?;
        let failed = self
            .builder
            .constant(solve::SolveValue::boolean(false), provenance)?;
        self.builder
            .check_assertion(assertion, failed, &[], provenance, |_, _, _| Ok(()))?;
        self.predicate_values[slot] = Some(failed);
        let leaves = lower_value_type_leaves(self.view, value_type, self.builder.arithmetic())?
            .iter()
            .map(|leaf| neutral_leaf(self.builder, leaf, provenance))
            .collect::<Result<_, _>>()?;
        Ok(LoweredValue::fixed(value_type, leaves))
    }

    pub(super) fn assertion_statement(
        &mut self,
        condition: dae::ExprId<'dae>,
        provenance: rumoca_core::Span,
    ) -> Result<(), solve::SolveProgramConstructionError> {
        let index = self.next_direct_assertion;
        let declaration = self
            .direct_assertions
            .get(index)
            .cloned()
            .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance })?;
        if index >= self.direct_assertion_count
            || declaration.predicate_output != self.assertion_output_base + index
        {
            return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
        }
        let predicate = self.expression(condition)?.only_register(provenance)?;
        let expressions = declaration
            .message_values
            .iter()
            .map(|&(value, _)| value)
            .collect::<Vec<_>>();
        let (captures, environment) =
            self.capture_environment_for_message(expressions.iter().copied())?;
        let context = self.region_context();
        let assertion = self
            .builder
            .assertion_output(declaration.predicate_output, provenance)?;
        let values = self.builder.check_assertion(
            assertion,
            predicate,
            &captures,
            provenance,
            move |builder, inputs, outputs| {
                let mut lowerer =
                    load_region_lowerer(builder, inputs, &environment, &context, provenance)?;
                for (expression, output) in expressions.iter().zip(outputs) {
                    let value = lowerer.expression(*expression)?.only_register(provenance)?;
                    lowerer.builder.store(*output, value, provenance)?;
                }
                Ok(())
            },
        )?;
        if values.len() != declaration.message_values.len() {
            return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
        }
        self.predicate_values[index] = Some(predicate);
        for ((_, output), value) in declaration.message_values.iter().zip(values) {
            let slot = output
                .checked_sub(self.assertion_output_base)
                .and_then(|slot| self.predicate_values.get_mut(slot))
                .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance })?;
            *slot = Some(value);
        }
        self.next_direct_assertion += 1;
        Ok(())
    }

    /// Add one more error-level assertion's predicate to the gate.
    pub(super) fn extend_assertion_gate(
        &self,
        gate: &mut AssertionGate<'program>,
        index: usize,
        provenance: rumoca_core::Span,
    ) -> Result<(), solve::SolveProgramConstructionError> {
        let predicate = self
            .predicate_values
            .get(index)
            .copied()
            .flatten()
            .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance })?;
        gate.predicates.push(predicate);
        gate.conjunction = None;
        Ok(())
    }

    /// The conjunction of the gate's predicates, built once per extension.
    fn assertion_gate_register(
        &mut self,
        gate: &mut AssertionGate<'program>,
        provenance: rumoca_core::Span,
    ) -> Result<solve::ProgramRegister<'program>, solve::SolveProgramConstructionError> {
        if let Some(conjunction) = gate.conjunction {
            return Ok(conjunction);
        }
        let (&first, rest) = gate
            .predicates
            .split_first()
            .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance })?;
        let mut conjunction = match self.enclosing_assertions {
            Some(outer) => {
                self.builder
                    .binary(solve::SolveBinaryOperator::And, outer, first, provenance)?
            }
            None => first,
        };
        for &predicate in rest {
            conjunction = self.builder.binary(
                solve::SolveBinaryOperator::And,
                conjunction,
                predicate,
                provenance,
            )?;
        }
        gate.conjunction = Some(conjunction);
        Ok(conjunction)
    }

    /// A nested statement inherits just the predicates that precede it.
    /// Its own assertions remain local to the selected arm or iteration.
    pub(super) fn with_statement_guard<T>(
        &mut self,
        gate: &mut AssertionGate<'program>,
        provenance: rumoca_core::Span,
        lower: impl FnOnce(&mut Self) -> Result<T, solve::SolveProgramConstructionError>,
    ) -> Result<T, solve::SolveProgramConstructionError> {
        if gate.predicates.is_empty() {
            return lower(self);
        }
        let valid = self.assertion_gate_register(gate, provenance)?;
        let parent = self.enclosing_assertions.replace(valid);
        let result = lower(self);
        self.enclosing_assertions = parent;
        result
    }

    /// Check the actual subscript inside the region, where its binders and
    /// reaching definitions exist. All in-range values still contribute to AD.
    pub(super) fn guarded_region_index(
        &mut self,
        rhs: dae::ExprId<'dae>,
        node: dae::ExpressionView<'dae>,
        provenance: rumoca_core::Span,
    ) -> Result<Option<LoweredValue<'program, 'dae>>, solve::SolveProgramConstructionError> {
        let Some(gate) = self.enclosing_assertions else {
            return Ok(None);
        };
        if !needs_index_guard(self.view, rhs, node) {
            return Ok(None);
        }
        let Some(checks) =
            guardable_index_checks(self.view, &mut self.totality, &self.callees, vec![rhs])
        else {
            return Ok(None);
        };
        if checks.is_empty() {
            return Ok(None);
        }
        self.guarded_value(rhs, node.value_type_id(), gate, &checks, provenance)
            .map(Some)
    }

    /// Whether every checked subscript holds a value inside its extent. Each
    /// subscript cannot fault, so evaluating it here is safe.
    fn subscripts_in_bounds(
        &mut self,
        checks: &[(dae::ExprId<'dae>, u32)],
        provenance: rumoca_core::Span,
    ) -> Result<solve::ProgramRegister<'program>, solve::SolveProgramConstructionError> {
        let arithmetic = self.builder.arithmetic();
        let integer = |value: i64| {
            solve::SolveValue::integer(arithmetic, value)
                .map_err(|_| solve::SolveProgramConstructionError::InvalidCallOutput { provenance })
        };
        let mut all = None;
        for &(subscript, extent) in checks {
            let index = self.expression(subscript)?.only_register(provenance)?;
            let one = self.builder.constant(integer(1)?, provenance)?;
            let last = self
                .builder
                .constant(integer(i64::from(extent))?, provenance)?;
            let low = self.builder.compare(
                solve::SolveCompareOperator::GreaterEqual,
                index,
                one,
                provenance,
            )?;
            let high = self.builder.compare(
                solve::SolveCompareOperator::LessEqual,
                index,
                last,
                provenance,
            )?;
            let inside =
                self.builder
                    .binary(solve::SolveBinaryOperator::And, low, high, provenance)?;
            all = Some(match all {
                None => inside,
                Some(all) => {
                    self.builder
                        .binary(solve::SolveBinaryOperator::And, all, inside, provenance)?
                }
            });
        }
        all.ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance })
    }

    /// An assignment statement's value. After a failed error-level assertion
    /// the call is aborted (MLS 3.7 §8.3.7), but solver, formal-derivative and
    /// state-selection evaluation still read the value and its derivative, so
    /// it is computed as before wherever that is valid. Only where a checked
    /// subscript is out of range after a failed assertion does the statement
    /// take a neutral value, so that fault cannot preempt the assertion, which
    /// the call reports. A right-hand side that cannot fault, or that can fault
    /// some other way, is computed exactly as before.
    pub(super) fn gated_function_definition_value(
        &mut self,
        definition: dae::FunctionDefinitionView<'dae>,
        gate: &mut AssertionGate<'program>,
    ) -> Result<(), solve::SolveProgramConstructionError> {
        // A result record that assembles a carried field (#686) has no value
        // as a whole: the owner stores its other fields after the body.
        if self.deferred_results.contains(&definition.id()) {
            return Ok(());
        }
        let rhs = definition.rhs();
        let checks = if gate.predicates.is_empty() {
            Vec::new()
        } else {
            guardable_index_checks(self.view, &mut self.totality, &self.callees, vec![rhs])
                .unwrap_or_default()
        };
        if checks.is_empty() {
            self.function_definition_value(definition)?;
            return Ok(());
        }
        if self.function_values.contains_key(&definition.id()) {
            return Ok(());
        }
        let provenance = definition.provenance().span();
        let gate = self.assertion_gate_register(gate, provenance)?;
        let value_type = function_value_type(self.view, definition.target(), provenance)?;
        let value = self.guarded_value(rhs, value_type, gate, &checks, provenance)?;
        self.function_values.insert(definition.id(), value);
        Ok(())
    }

    fn guarded_value(
        &mut self,
        rhs: dae::ExprId<'dae>,
        value_type: dae::ValueTypeId<'dae>,
        gate: solve::ProgramRegister<'program>,
        checks: &[(dae::ExprId<'dae>, u32)],
        provenance: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let in_bounds = self.subscripts_in_bounds(checks, provenance)?;
        let gate =
            self.builder
                .binary(solve::SolveBinaryOperator::Or, gate, in_bounds, provenance)?;
        let pending = self.pending_predicates(std::iter::once(rhs))?;
        let leaf_types = lower_value_type_leaves(self.view, value_type, self.builder.arithmetic())?;
        let value_leaf_count = leaf_types.len();
        let mut output_types = leaf_types.clone();
        output_types.extend(self.pending_slot_types(&pending));
        // This conditional already checks all the reads in its RHS. Its true
        // region executes with those checks discharged.
        let outer = self.enclosing_assertions.take();
        let environment = self.capture_environment_for(std::iter::once(rhs));
        self.enclosing_assertions = outer;
        let (captures, environment) = environment?;
        let context = self.region_context();
        let true_environment = environment.clone();
        let true_context = context.clone();
        let true_pending = pending.clone();
        let false_pending = pending.clone();
        let destinations = self.builder.conditional(
            gate,
            &captures,
            output_types,
            provenance,
            move |builder, inputs, outputs| {
                lower_region_conditional(
                    builder,
                    inputs,
                    &[],
                    outputs,
                    &true_environment,
                    &true_context,
                    RegionConditional {
                        value_type,
                        operands: vec![rhs],
                        pending: true_pending,
                        provenance,
                    },
                )
            },
            move |builder, inputs, outputs| {
                let mut lowerer =
                    load_region_lowerer(builder, inputs, &environment, &context, provenance)?;
                let mut values = Vec::with_capacity(outputs.len());
                for leaf in &leaf_types {
                    values.push(neutral_leaf(&mut *lowerer.builder, leaf, provenance)?);
                }
                for slot in false_pending {
                    values.push(lowerer.inactive_slot(slot, provenance)?);
                }
                if values.len() != outputs.len() {
                    return Err(solve::SolveProgramConstructionError::InvalidCallOutput {
                        provenance,
                    });
                }
                for (output, source) in outputs.iter().zip(values) {
                    lowerer.builder.store(*output, source, provenance)?;
                }
                Ok(())
            },
        )?;
        for slot in pending {
            let predicate = self.inactive_slot(slot, provenance)?;
            let value = self
                .predicate_values
                .get_mut(slot)
                .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance })?;
            if value.replace(predicate).is_some() {
                return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
            }
        }
        Ok(LoweredValue::fixed(
            value_type,
            destinations[..value_leaf_count].to_vec(),
        ))
    }
}

/// A zero, false or 0 constant of `leaf`'s element type, filled to its shape.
fn neutral_leaf<'program>(
    builder: &mut solve::TypedProgramBuilder<'program>,
    leaf: &solve::SolveValueType,
    provenance: rumoca_core::Span,
) -> Result<solve::ProgramRegister<'program>, solve::SolveProgramConstructionError> {
    let value = match leaf.element_type() {
        solve::SolveScalarType::Real { .. } => solve::SolveValue::real(builder.arithmetic(), 0.0),
        solve::SolveScalarType::Integer(_) => solve::SolveValue::integer(builder.arithmetic(), 0)
            .map_err(|_| {
            solve::SolveProgramConstructionError::InvalidCallOutput { provenance }
        })?,
        solve::SolveScalarType::Boolean => solve::SolveValue::boolean(false),
    };
    let scalar = builder.constant(value, provenance)?;
    if leaf.dimensions().is_empty() {
        Ok(scalar)
    } else {
        builder.fill(scalar, leaf.dimensions().to_vec(), provenance)
    }
}

pub(super) type ParameterChecks<'dae> =
    Option<std::sync::Arc<[(dae::FunctionParameterId<'dae>, u32)]>>;

/// Project the checks of a straight-line body onto its input formals once,
/// when its owner is registered. A local subscript has no value in a caller's
/// frame. A conditional read need not execute, so it cannot justify skipping
/// a call even after an assertion failed.
pub(super) fn parameter_checks<'dae>(
    view: dae::DaeView<'dae>,
    function: dae::FunctionView<'dae>,
    callees: &HashMap<dae::ExprId<'dae>, CalleeInterface<'dae>>,
) -> ParameterChecks<'dae> {
    if !function.parameters().any(|input| {
        view.value_type(input.value_type()).is_some_and(|ty| {
            ty.dimensions().is_empty() && ty.scalar_type() == dae::ScalarType::Integer
        })
    }) {
        return None;
    }
    let mut roots: Vec<_> = function.result_values().rhs_iter().collect();
    for statement in function.statements() {
        match statement {
            dae::FunctionStatementView::Assignment { definition } => roots.push(definition.rhs()),
            dae::FunctionStatementView::AssignmentGroup { definitions } => {
                roots.extend(definitions.rhs_iter());
            }
            _ => return None,
        }
    }
    let checks = guardable_index_checks(view, &mut FaultMemo::new(), callees, roots)?;
    let mut bounds = std::collections::BTreeMap::new();
    for (index, extent) in checks {
        let dae::ExpressionOperation::Coordinate(dae::CoordinateView::FunctionParameter(input)) =
            view.expression(index)?.operation()
        else {
            return None;
        };
        if input.function() != function.id() {
            return None;
        }
        // Every indexed axis starts at one. Its narrowest extent therefore
        // covers all accesses made with the same formal.
        let bound = bounds.entry(input).or_insert(extent);
        *bound = (*bound).min(extent);
    }
    (!bounds.is_empty()).then(|| bounds.into_iter().collect())
}

/// Scalar subscripts whose range checks are the only way evaluation can fail.
/// A call can contribute a check only when its owner supplies a complete
/// proof and all arguments can be evaluated without fault or effect.
fn guardable_index_checks<'dae>(
    view: dae::DaeView<'dae>,
    totality: &mut FaultMemo<'dae>,
    callees: &HashMap<dae::ExprId<'dae>, CalleeInterface<'dae>>,
    mut pending: Vec<dae::ExprId<'dae>>,
) -> Option<Vec<(dae::ExprId<'dae>, u32)>> {
    let mut checks = Vec::new();
    let mut seen = std::collections::HashSet::new();
    while let Some(expression) = pending.pop() {
        if !seen.insert(expression) || total_conditionals::is_total(view, totality, expression) {
            continue;
        }
        let node = view.expression(expression)?;
        match node.operation() {
            dae::ExpressionOperation::Call {
                function,
                owner,
                arguments,
                ..
            } => {
                let bounds = callees.get(&owner)?.index_checks.as_deref()?;
                if bounds.iter().any(|(input, _)| input.function() != function)
                    || !arguments
                        .iter()
                        .all(|arg| total_conditionals::is_total(view, totality, arg))
                {
                    return None;
                }
                for &(input, extent) in bounds {
                    checks.push((arguments.get(input.ordinal() as usize)?, extent));
                }
            }
            dae::ExpressionOperation::Index { base, subscripts } => {
                checks.extend(index_checks(view, totality, base, subscripts)?);
                pending.push(base);
            }
            dae::ExpressionOperation::Conditional(_) => return None,
            _ => {
                let (own, operands) = DaeFaults::new(view, &[]).own_class(expression, node);
                if !own.is_prunable() {
                    return None;
                }
                pending.extend(operands);
            }
        }
    }
    Some(checks)
}

/// The range checks of one access, one per indexed axis.
fn index_checks<'dae>(
    view: dae::DaeView<'dae>,
    totality: &mut FaultMemo<'dae>,
    base: dae::ExprId<'dae>,
    subscripts: dae::SubscriptsView<'dae>,
) -> Option<Vec<(dae::ExprId<'dae>, u32)>> {
    let extents = view.expression(base)?.value_type().dimensions();
    if subscripts.len() > extents.len() {
        return None;
    }
    let mut checks = Vec::new();
    for (subscript, &extent) in subscripts.iter().zip(extents) {
        checks.extend(guardable_subscript(view, totality, subscript, extent)?);
    }
    Some(checks)
}

/// One subscript's range check against the extent `DaeFaults` proves bounds
/// with: a scalar Integer subscript that cannot fault itself, so hoisting it
/// adds no fault. A whole-axis subscript needs no check; `None` when the
/// subscript cannot be checked this way.
fn guardable_subscript<'dae>(
    view: dae::DaeView<'dae>,
    totality: &mut FaultMemo<'dae>,
    subscript: dae::SubscriptView<'dae>,
    extent: u32,
) -> Option<Option<(dae::ExprId<'dae>, u32)>> {
    match subscript {
        dae::SubscriptView::Whole { .. } => Some(None),
        dae::SubscriptView::Index { expression, .. } => {
            let node = view.expression(expression)?;
            (node.value_type().dimensions().is_empty()
                && node.value_type().scalar_type() == dae::ScalarType::Integer
                && total_conditionals::is_total(view, totality, expression))
            .then_some(Some((expression, extent)))
        }
        dae::SubscriptView::Slice { .. } => None,
    }
}
