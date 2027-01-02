//! Exact computed Integer actuals, Integer-exponent Real powers, and Integer
//! quotients and comparisons use one canonical typed expression owner
//! (SPEC_0040 SOLVE-C85/C86).

use super::*;
use crate::lower::call_scoped_actions::CallAssertionProjection;
use rumoca_core::Span;

pub(super) struct RegisteredExactExpression<'dae> {
    call: RegisteredCall<'dae>,
    assertion_projections: Box<[CallAssertionProjection]>,
}

pub(crate) struct ExactExpressionForm<'dae> {
    expression: dae::ExprId<'dae>,
    inputs: Vec<(
        ExpressionInput<'dae>,
        dae::ValueTypeId<'dae>,
        dae::ExprId<'dae>,
    )>,
}

#[derive(Clone, Copy)]
enum ExpressionInput<'dae> {
    /// A model coordinate, passed to the owner as a scalar input.
    Coordinate(ModelCoordinateKey<'dae>),
    /// A loop-binder value the expression reads, passed after the coordinates.
    Binder(dae::DomainId<'dae>, u32),
}

/// What an expression may contain to be owned.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Containment {
    /// Coordinates and binders only: a computed Integer actual or an
    /// Integer-exponent Real power.
    Closed,
    /// Nested pure calls are registered with their assertion ownership: an
    /// Integer quotient or comparison.
    WithCalls,
}

impl<'dae> ExactExpressionForm<'dae> {
    /// The owner form of a computed Integer actual or an Integer-exponent Real
    /// power; an expression outside those forms or reading a call is refused.
    pub(crate) fn admit(
        view: dae::DaeView<'dae>,
        expression: dae::ExprId<'dae>,
    ) -> Result<Self, solve::SolveProgramConstructionError> {
        let node = view
            .expression(expression)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        let provenance = node.provenance().span();
        let admitted = !node.value_type().is_record()
            && (node.value_type().scalar_type() == dae::ScalarType::Integer
                || Self::is_real_integer_power(view, expression));
        if !admitted {
            return Err(solve::SolveProgramConstructionError::InvalidCallInterface { provenance });
        }
        Self::collect(view, expression, Containment::Closed)
    }

    /// The owner form of an Integer quotient or comparison, or of a call that
    /// forwards a record field's assigned state (#686), or `None` for any
    /// other expression.
    pub(crate) fn try_admit(
        view: dae::DaeView<'dae>,
        expression: dae::ExprId<'dae>,
    ) -> Result<Option<Self>, solve::SolveProgramConstructionError> {
        let node = view
            .expression(expression)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        if !needs_integer_owner(view, node) && !forwards_assigned_states(view, expression, node) {
            return Ok(None);
        }
        Self::collect(view, expression, Containment::WithCalls).map(Some)
    }

    fn collect(
        view: dae::DaeView<'dae>,
        expression: dae::ExprId<'dae>,
        containment: Containment,
    ) -> Result<Self, solve::SolveProgramConstructionError> {
        let node = view
            .expression(expression)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        let provenance = node.provenance().span();
        let mut supported = true;
        let mut readers = HashMap::new();
        let mut binders = HashMap::new();
        let mut owned_domains = BTreeSet::new();
        dae::for_each_expression(view, expression, |expression, node| {
            match node.operation() {
                dae::ExpressionOperation::Coordinate(dae::CoordinateView::Binder(binder)) => {
                    binders
                        .entry((binder.domain(), binder.ordinal()))
                        .or_insert((node.value_type_id(), expression));
                }
                dae::ExpressionOperation::Coordinate(coordinate) => {
                    supported &=
                        collect_coordinate_reader(coordinate, node, expression, &mut readers);
                }
                dae::ExpressionOperation::Call { .. } => {
                    supported &= containment == Containment::WithCalls;
                }
                dae::ExpressionOperation::FunctionValue { .. }
                | dae::ExpressionOperation::FunctionConditionalOutput { .. }
                | dae::ExpressionOperation::FunctionFoldParameter { .. }
                | dae::ExpressionOperation::FunctionFoldOutput { .. }
                | dae::ExpressionOperation::ClockTransfer { .. }
                | dae::ExpressionOperation::StringConversion { .. } => supported = false,
                dae::ExpressionOperation::Comprehension { domain, .. } => {
                    owned_domains.insert(domain.index());
                }
                _ => {}
            }
        });
        if !supported {
            return Err(solve::SolveProgramConstructionError::InvalidCallInterface { provenance });
        }
        let mut inputs: Vec<_> =
            model_coordinates::collect_model_coordinate_types(view, [expression], [], provenance)?
                .into_iter()
                .map(|(key, ty)| (ExpressionInput::Coordinate(key), ty, readers[&key]))
                .collect();
        let mut binders: Vec<_> = binders.into_iter().collect();
        binders.retain(|((domain, _), _)| !owned_domains.contains(&domain.index()));
        binders.sort_by_key(|((domain, ordinal), _)| (domain.index(), *ordinal));
        inputs.extend(
            binders
                .into_iter()
                .map(|((domain, ordinal), (ty, expression))| {
                    (ExpressionInput::Binder(domain, ordinal), ty, expression)
                }),
        );
        Ok(Self { expression, inputs })
    }

    pub(crate) fn is_real_integer_power(
        view: dae::DaeView<'dae>,
        expression: dae::ExprId<'dae>,
    ) -> bool {
        let Some(node) = view.expression(expression) else {
            return false;
        };
        if node.value_type().scalar_type() != dae::ScalarType::Real {
            return false;
        }
        let dae::ExpressionOperation::Binary { operator, lhs, rhs } = node.operation() else {
            return false;
        };
        super::super::literal_power_plan(view, operator, lhs, rhs).is_none()
            && matches!(
                operator,
                dae::BinaryOperator::Power | dae::BinaryOperator::ElementwisePower
            )
            && view
                .expression(rhs)
                .is_some_and(|rhs| rhs.value_type().scalar_type() == dae::ScalarType::Integer)
            && (operator == dae::BinaryOperator::ElementwisePower
                || view
                    .expression(lhs)
                    .is_some_and(|lhs| lhs.value_type().is_scalar()))
    }

    pub(crate) fn input_readers(&self) -> impl Iterator<Item = dae::ExprId<'dae>> + '_ {
        self.inputs.iter().map(|(_, _, reader)| *reader)
    }

    fn load_inputs<'builder, 'program>(
        &self,
        view: dae::DaeView<'dae>,
        builder: &'builder mut solve::TypedProgramBuilder<'program>,
        inputs: &[solve::ProgramSlot<'program>],
        provenance: Span,
    ) -> Result<ExpressionLowerer<'builder, 'program, 'dae>, solve::SolveProgramConstructionError>
    {
        let mut lowerer = ExpressionLowerer::for_model_coordinates(view, builder, HashMap::new());
        for ((key, ty, _), input) in self.inputs.iter().zip(inputs) {
            let register = lowerer.builder.load(*input, provenance)?;
            match key {
                ExpressionInput::Coordinate(key) => {
                    lowerer
                        .model_coordinates
                        .insert(*key, LoweredValue::scalar(*ty, register));
                }
                ExpressionInput::Binder(domain, ordinal) => {
                    lowerer.binders.insert((domain.index(), *ordinal), register);
                }
            }
        }
        Ok(lowerer)
    }
}

fn collect_coordinate_reader<'dae>(
    coordinate: dae::CoordinateView<'dae>,
    node: dae::ExpressionView<'dae>,
    expression: dae::ExprId<'dae>,
    readers: &mut HashMap<ModelCoordinateKey<'dae>, dae::ExprId<'dae>>,
) -> bool {
    let Some(key) =
        ModelCoordinateKey::from_view(coordinate).filter(|_| !node.value_type().is_record())
    else {
        return false;
    };
    readers.entry(key).or_insert(expression);
    true
}

/// A scalar call whose arguments forward a record field's value or absence
/// (`PassAssigned`, #686). A scalar row has no assigned-state form, so the
/// whole call is one typed owner: the state flows between its nested calls
/// inside that owner, and the row reads only its value and assertion slots.
fn forwards_assigned_states<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
    node: dae::ExpressionView<'dae>,
) -> bool {
    if !matches!(node.operation(), dae::ExpressionOperation::Call { .. })
        || node.value_type().is_record()
        || !node.value_type().is_scalar()
    {
        return false;
    }
    let mut forwards = false;
    dae::for_each_expression(view, expression, |_, node| {
        forwards |= matches!(
            node.operation(),
            dae::ExpressionOperation::PassAssigned { .. }
        );
    });
    forwards
}

pub(super) fn needs_integer_owner<'dae>(
    view: dae::DaeView<'dae>,
    node: dae::ExpressionView<'dae>,
) -> bool {
    match node.operation() {
        dae::ExpressionOperation::Unary {
            operator: dae::UnaryOperator::Negate,
            ..
        }
        | dae::ExpressionOperation::Binary {
            operator:
                dae::BinaryOperator::Add
                | dae::BinaryOperator::Subtract
                | dae::BinaryOperator::Multiply
                | dae::BinaryOperator::ElementwiseAdd
                | dae::BinaryOperator::ElementwiseSubtract
                | dae::BinaryOperator::ElementwiseMultiply,
            ..
        } => node.value_type().scalar_type() == dae::ScalarType::Integer,
        dae::ExpressionOperation::Builtin {
            builtin:
                dae::PureBuiltin::Div
                | dae::PureBuiltin::Mod
                | dae::PureBuiltin::Rem
                | dae::PureBuiltin::Abs
                | dae::PureBuiltin::Sign
                | dae::PureBuiltin::Sum
                | dae::PureBuiltin::Product
                | dae::PureBuiltin::Min
                | dae::PureBuiltin::Max
                | dae::PureBuiltin::Integer,
            ..
        } => node.value_type().scalar_type() == dae::ScalarType::Integer,
        dae::ExpressionOperation::Binary {
            operator:
                dae::BinaryOperator::Equal
                | dae::BinaryOperator::NotEqual
                | dae::BinaryOperator::Less
                | dae::BinaryOperator::LessEqual
                | dae::BinaryOperator::Greater
                | dae::BinaryOperator::GreaterEqual,
            lhs,
            rhs,
        } => [lhs, rhs].into_iter().all(|operand| {
            // MLS §3.5, §6.7: compare Integer operands in their declared
            // type; only a mixed Real operand requires language conversion.
            view.expression(operand)
                .expect("checked comparison operand resolves")
                .value_type()
                .scalar_type()
                == dae::ScalarType::Integer
        }),
        _ => false,
    }
}

impl<'dae> PureCallRegistry<'dae> {
    pub(crate) fn register_exact_expression(
        &mut self,
        view: dae::DaeView<'dae>,
        form: &ExactExpressionForm<'dae>,
    ) -> Result<RegisteredCall<'dae>, CallLoweringError> {
        if let Some(registered) = self.identities.expressions.get(&form.expression) {
            return Ok(registered.call.clone());
        }
        let node = view
            .expression(form.expression)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        let provenance = node.provenance().span();
        let inputs = form
            .inputs
            .iter()
            .map(|(_, ty, _)| lower_primitive_type(view, *ty, self.arithmetic()))
            .collect::<Result<Vec<_>, _>>()?;
        let output = lower_primitive_type(view, node.value_type_id(), self.arithmetic())?;
        let (callees, predicate_ranges, assertions, assertion_slots, selected_calls) =
            self.register_expression_calls(view, [(form.expression, ())], Default::default())?;
        let assertion_projections = assertions.iter().map(|entry| entry.projection).collect();
        let assertions = assertions
            .into_iter()
            .map(|entry| {
                let target_start = entry.slot_start.checked_add(1).ok_or(
                    solve::SolveProgramConstructionError::InvalidCallOutput { provenance },
                )?;
                entry
                    .assertion
                    .project_outputs(entry.source_result_count, target_start)
            })
            .collect::<Result<Vec<_>, _>>()?;
        let mut outputs = vec![solve::SolvePureCallOutput::result(output.clone())];
        outputs.extend(assertion_slots.iter().map(AssertionSlot::output));
        let recursive = callees.values().any(|callee| callee.recursive);
        let scalar_storable = callees.values().all(|callee| callee.scalar_storable);
        let identity = self.identities.issue(provenance)?;
        let callees = std::sync::Arc::new(callees);
        let predicate_ranges = std::sync::Arc::new(predicate_ranges);
        let owner = self.table.add_owner(
            identity,
            inputs,
            outputs,
            provenance,
            |builder, inputs, outputs| {
                let mut lowerer = form.load_inputs(view, builder, inputs, provenance)?;
                lowerer.selected_calls = selected_calls.clone();
                lowerer.callees = std::sync::Arc::clone(&callees);
                lowerer.predicate_ranges = std::sync::Arc::clone(&predicate_ranges);
                lowerer.predicate_values = vec![None; assertion_slots.len()];
                lowerer.assertion_slots = assertion_slots.clone();
                lowerer.assertion_output_base = 1;
                let value = lowerer
                    .expression(form.expression)?
                    .only_register(provenance)?;
                lowerer.builder.store(outputs[0], value, provenance)?;
                for (&output, value) in outputs[1..].iter().zip(lowerer.predicate_values) {
                    let value =
                        value.ok_or(solve::SolveProgramConstructionError::InvalidCallOutput {
                            provenance,
                        })?;
                    lowerer.builder.store(output, value, provenance)?;
                }
                Ok(())
            },
        )?;
        let site = self
            .table
            .call_site(owner)
            .ok_or(solve::SolveProgramConstructionError::UnknownCallOwner { provenance })?;
        let registered = RegisteredCall {
            site,
            callee: CalleeInterface {
                index_checks: Default::default(),
                carried: Default::default(),
                owner,
                result_layout: std::sync::Arc::new(FunctionResultsLayout::scalar_expression(
                    node.value_type_id(),
                    output,
                )),
                result_leaf_count: 1,
                assertion_slots,
                assertions: assertions.into(),
                recursive,
                scalar_storable,
            },
        };
        self.identities.expressions.insert(
            form.expression,
            RegisteredExactExpression {
                call: registered.clone(),
                assertion_projections,
            },
        );
        Ok(registered)
    }

    pub(in crate::lower) fn exact_assertion_projection(
        &self,
        expression: dae::ExprId<'dae>,
        assertion: usize,
    ) -> Option<CallAssertionProjection> {
        self.identities
            .expressions
            .get(&expression)?
            .assertion_projections
            .get(assertion)
            .copied()
    }
}
