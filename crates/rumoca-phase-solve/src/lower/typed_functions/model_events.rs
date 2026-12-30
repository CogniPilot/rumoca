//! Checked model-event transaction construction over the shared typed lowerer.

use std::collections::HashMap;

use rumoca_ir_dae as dae;
use rumoca_ir_solve as solve;

use super::{
    AssertionSlot, CallLoweringError, ExpressionLowerer, LoweredValue, PureCallRegistry,
    RegisteredAssertion, lower_primitive_type, lower_value_type_leaves,
    model_calls::RegisteredExpressionAssertion,
    model_coordinates::{ModelCoordinateKey, collect_model_coordinate_types},
    regions::{RegionOutput, RegionValues, lower_region_values},
};
use crate::LowerError;
use crate::layout::LoweredLayout;
use crate::lower::call_scoped_actions::CallAssertionProjection;
use crate::lower::clocks::LoweredClocks;
use crate::lower::{
    delay_value_scalar_slot, pre_variable_scalar_slot, previous_value_index, variable_scalar_slot,
};

pub(in crate::lower) struct PendingEventTransaction<'dae> {
    site: solve::SolvePureCallSite,
    inputs: Vec<(solve::ScalarSlot, solve::SolveValueType)>,
    targets: Vec<(
        solve::ScalarSlot,
        solve::SolveValueType,
        solve::EventTransactionActivation,
    )>,
    target_variables: Vec<dae::VariableId<'dae>>,
    same_tick_value_reads: Vec<dae::ExprId<'dae>>,
    producer_owners: Vec<solve::EventTransactionProducerOwner>,
    assertions: Vec<(solve::SolveEventAction, CallAssertionProjection)>,
    statement_count: usize,
    clock_owners: Vec<solve::PeriodicClockId>,
    provenance: rumoca_core::ProvenanceSpan,
}

impl<'dae> PendingEventTransaction<'dae> {
    pub(in crate::lower) fn target_projections(
        &self,
    ) -> impl Iterator<
        Item = (
            dae::VariableId<'dae>,
            solve::ScalarSlot,
            &solve::SolveValueType,
        ),
    > {
        self.target_variables
            .iter()
            .copied()
            .zip(self.targets.iter())
            .map(|(variable, (base, value_type, _))| (variable, *base, value_type))
    }

    #[cfg(test)]
    pub(super) fn input_types(&self) -> impl Iterator<Item = &solve::SolveValueType> {
        self.inputs.iter().map(|(_, value_type)| value_type)
    }

    #[cfg(test)]
    pub(super) fn target_types(&self) -> impl Iterator<Item = &solve::SolveValueType> {
        self.targets.iter().map(|(_, value_type, _)| value_type)
    }

    #[cfg(test)]
    pub(super) fn target_clock_owners(
        &self,
    ) -> impl Iterator<Item = Option<solve::PeriodicClockId>> + '_ {
        self.targets
            .iter()
            .map(|(_, _, activation)| activation.periodic_clock())
    }

    #[cfg(test)]
    pub(super) const fn statement_count(&self) -> usize {
        self.statement_count
    }

    pub(in crate::lower) fn clock_owners(&self) -> &[solve::PeriodicClockId] {
        &self.clock_owners
    }

    #[cfg(test)]
    pub(super) const fn site(&self) -> &solve::SolvePureCallSite {
        &self.site
    }

    pub(in crate::lower) fn push_producer_owner(
        &mut self,
        owner: solve::EventTransactionProducerOwner,
    ) {
        self.producer_owners.push(owner);
    }

    pub(in crate::lower) fn same_tick_value_reads(&self) -> &[dae::ExprId<'dae>] {
        &self.same_tick_value_reads
    }

    /// The compiler-issued assertion projections this transaction publishes.
    pub(in crate::lower) fn assertion_projections(
        &self,
    ) -> impl Iterator<Item = CallAssertionProjection> + '_ {
        self.assertions.iter().map(|(_, projection)| *projection)
    }

    pub(in crate::lower) fn provenance(&self) -> rumoca_core::Span {
        self.provenance.span()
    }

    pub(in crate::lower) fn finish(
        self,
        action_indices: &HashMap<CallAssertionProjection, Vec<usize>>,
    ) -> Result<solve::EventTransactionProgram, LowerError> {
        let span = self.provenance.span();
        let mut assertions = Vec::with_capacity(self.assertions.len());
        let mut assertion_action_indices = Vec::with_capacity(self.assertions.len());
        for (action, projection) in self.assertions {
            let action_indices = action_indices.get(&projection).cloned().ok_or_else(|| {
                LowerError::contract(
                    "event transaction lost its compiler-issued assertion action projection",
                    span,
                )
            })?;
            assertions.push(action);
            assertion_action_indices.push(action_indices);
        }
        solve::EventTransactionProgram::checked(
            solve::EventTransactionConstruction {
                site: self.site,
                inputs: self.inputs,
                targets: self.targets,
                producer_owners: self.producer_owners,
                assertions,
                assertion_action_indices,
                statement_count: self.statement_count,
                clock_owners: self.clock_owners,
            },
            self.provenance,
        )
        .map_err(Into::into)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum RegionActivation<'dae> {
    Periodic(dae::ClockId<'dae>),
    Initial,
    Terminal(dae::TerminalId<'dae>),
}

impl<'dae> RegionActivation<'dae> {
    fn from_trigger(view: dae::DaeView<'dae>, trigger: dae::ConditionId<'dae>) -> Option<Self> {
        match view.condition(trigger)?.operation() {
            dae::ConditionOperation::Clock(clock) => Some(Self::Periodic(clock)),
            dae::ConditionOperation::Initial => Some(Self::Initial),
            dae::ConditionOperation::Discrete(expression) => {
                match view.expression(expression)?.operation() {
                    dae::ExpressionOperation::Coordinate(dae::CoordinateView::Terminal(id)) => {
                        Some(Self::Terminal(id))
                    }
                    _ => None,
                }
            }
            _ => None,
        }
    }

    fn clock(self) -> Option<dae::ClockId<'dae>> {
        match self {
            Self::Periodic(clock) => Some(clock),
            Self::Initial | Self::Terminal(_) => None,
        }
    }

    fn parameter(
        self,
        layout: &LoweredLayout<'dae>,
        provenance: rumoca_core::Span,
    ) -> Result<usize, LowerError> {
        match self {
            Self::Periodic(clock) => layout
                .clock_activations
                .get(clock.index() as usize)
                .copied()
                .ok_or_else(|| {
                    LowerError::contract("clock activation has no Solve slot", provenance)
                }),
            Self::Initial => layout
                .solve_layout
                .initial_event_parameter_index
                .ok_or_else(|| {
                    LowerError::contract("initial activation has no Solve slot", provenance)
                }),
            Self::Terminal(_) => terminal_parameter(layout, provenance),
        }
    }

    fn lower(
        trigger: Option<Self>,
        layout: &LoweredLayout<'dae>,
        clocks: &LoweredClocks<'dae>,
        provenance: rumoca_core::Span,
    ) -> Result<solve::EventTransactionActivation, LowerError> {
        Ok(match trigger {
            None => solve::EventTransactionActivation::Unclocked,
            Some(Self::Periodic(clock)) => {
                solve::EventTransactionActivation::Periodic(clocks.clock(clock)?)
            }
            Some(value @ Self::Initial) => solve::EventTransactionActivation::Initial {
                parameter_index: value.parameter(layout, provenance)?,
            },
            Some(value @ Self::Terminal(_)) => solve::EventTransactionActivation::Terminal {
                parameter_index: value.parameter(layout, provenance)?,
            },
        })
    }
}

#[derive(Clone, Copy)]
struct EligibleEventDefinition<'dae> {
    target: dae::ModelEventTarget<'dae>,
    value: dae::ExprId<'dae>,
    value_type: dae::ValueTypeId<'dae>,
    activation: Option<RegionActivation<'dae>>,
}

/// A contiguous source region. Section statements on opposite sides of
/// a when must see different reaching definitions (MLS §11.1.2).
struct EventRegion<'dae> {
    trigger: dae::ConditionId<'dae>,
    activation: Option<RegionActivation<'dae>>,
    members: Vec<usize>,
}

struct EligibleEventTransaction<'dae> {
    activations: Vec<RegionActivation<'dae>>,
    regions: Vec<EventRegion<'dae>>,
    definitions: Vec<EligibleEventDefinition<'dae>>,
    statement_count: usize,
}

type EventAssertion<'dae> = RegisteredExpressionAssertion<'dae, Option<RegionActivation<'dae>>>;

impl<'dae> PureCallRegistry<'dae> {
    fn add_event_transaction_owner(
        &mut self,
        view: dae::DaeView<'dae>,
        transaction: &EligibleEventTransaction<'dae>,
        coordinate_types: &[(ModelCoordinateKey<'dae>, dae::ValueTypeId<'dae>)],
        provenance: rumoca_core::Span,
    ) -> Result<(solve::SolvePureCallSite, Vec<EventAssertion<'dae>>), CallLoweringError> {
        let definitions = &transaction.definitions;
        let (callees, predicate_ranges, assertions, assertion_slots, selected_calls) = self
            .register_expression_calls(
                view,
                definitions
                    .iter()
                    .map(|definition| (definition.value, definition.activation)),
                Default::default(),
            )?;
        let (coordinate_inputs, inputs, outputs) = event_transaction_interface(
            view,
            transaction,
            coordinate_types,
            &assertion_slots,
            self.arithmetic(),
        )?;
        let identity = self.identities.issue(provenance)?;
        let owner = self.table.add_owner(
            identity,
            inputs,
            outputs,
            provenance,
            |builder, inputs, outputs| {
                let (coordinate_slots, activation_slots) = inputs.split_at(coordinate_inputs.len());
                let model_coordinates = coordinate_types
                    .iter()
                    .zip(coordinate_slots)
                    .map(|((key, value_type), input)| {
                        let register = builder.load(*input, provenance)?;
                        Ok((*key, LoweredValue::scalar(*value_type, register)))
                    })
                    .collect::<Result<HashMap<_, _>, solve::SolveProgramConstructionError>>()?;
                let activations = transaction
                    .activations
                    .iter()
                    .copied()
                    .zip(activation_slots)
                    .map(|(activation, input)| {
                        builder
                            .load(*input, provenance)
                            .map(|value| (activation, value))
                    })
                    .collect::<Result<HashMap<_, _>, _>>()?;
                let mut lowerer = ExpressionLowerer {
                    callees: callees.into(),
                    predicate_ranges: predicate_ranges.into(),
                    predicate_values: vec![None; assertion_slots.len()],
                    assertion_slots: assertion_slots.clone(),
                    assertion_output_base: definitions.len(),
                    selected_calls: selected_calls.clone(),
                    ..ExpressionLowerer::for_model_coordinates(view, builder, model_coordinates)
                };
                let mut values = vec![None; definitions.len()];
                for region in &transaction.regions {
                    lower_event_region(
                        &mut lowerer,
                        definitions,
                        &region.members,
                        region.activation.map(|trigger| activations[&trigger]),
                        provenance,
                        &mut values,
                    )?;
                }
                store_transaction_outputs(&mut lowerer, values, outputs, provenance)
            },
        )?;
        let site = self
            .table
            .call_site(owner)
            .ok_or(solve::SolveProgramConstructionError::UnknownCallOwner { provenance })?;
        Ok((site, assertions))
    }
}

fn store_transaction_outputs<'program, 'dae>(
    lowerer: &mut ExpressionLowerer<'_, 'program, 'dae>,
    values: Vec<Option<LoweredValue<'program, 'dae>>>,
    outputs: &[solve::ProgramSlot<'program>],
    provenance: rumoca_core::Span,
) -> Result<(), solve::SolveProgramConstructionError> {
    let value_count = values.len();
    for (value, output) in values.into_iter().zip(outputs) {
        let register = value
            .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance })?
            .only_register(provenance)?;
        lowerer.builder.store(*output, register, provenance)?;
    }
    for (slot, output) in outputs[value_count..].iter().enumerate() {
        let predicate = lowerer.published_slot(slot, provenance)?;
        lowerer.builder.store(*output, predicate, provenance)?;
    }
    Ok(())
}

/// Lower ordinary statements in place and activated statements lazily.
///
/// The true region evaluates every target definition together, retaining one
/// construction-issued call scope across mixed aggregate outputs. The false
/// region copies the aligned current target values and returns `true` for any
/// call-scoped assertion predicate, so an inactive clock cannot execute work
/// or fail an assertion. The outer transaction later commits the complete
/// tuple atomically. Each later region captures the current definitions
/// published here. Explicit `pre` coordinates retain their entry registers.
fn lower_event_region<'program, 'dae>(
    lowerer: &mut ExpressionLowerer<'_, 'program, 'dae>,
    definitions: &[EligibleEventDefinition<'dae>],
    members: &[usize],
    activation: Option<solve::ProgramRegister<'program>>,
    provenance: rumoca_core::Span,
    values: &mut [Option<LoweredValue<'program, 'dae>>],
) -> Result<(), solve::SolveProgramConstructionError> {
    let lowered = if let Some(activation) = activation {
        activated_assignment_group(lowerer, definitions, members, activation, provenance)?
    } else {
        lowerer.plan_eager_demand(members.iter().map(|&index| definitions[index].value));
        members
            .iter()
            .map(|&index| {
                let definition = definitions[index];
                let value = lowerer.expression(definition.value)?;
                lowerer.coerce_value(value, definition.value_type, provenance)
            })
            .collect::<Result<_, _>>()?
    };
    for (&index, value) in members.iter().zip(lowered) {
        lowerer.model_coordinates.insert(
            model_event_target_key(definitions[index].target),
            value.clone(),
        );
        values[index] = Some(value);
    }
    Ok(())
}

/// Append each member's fallback coordinate leaves to `captures`, returning the
/// capture range that belongs to each member.
///
/// The fallback is the value the target keeps when its activation is false, so
/// every member contributes one contiguous range even when its type is compound.
fn extend_with_fallback_captures<'program, 'dae>(
    lowerer: &ExpressionLowerer<'_, 'program, 'dae>,
    definitions: &[EligibleEventDefinition<'dae>],
    members: &[usize],
    captures: &mut Vec<solve::ProgramRegister<'program>>,
    provenance: rumoca_core::Span,
) -> Result<Vec<std::ops::Range<usize>>, solve::SolveProgramConstructionError> {
    let mut fallback_ranges = Vec::with_capacity(members.len());
    for &index in members {
        let definition = definitions[index];
        let fallback = lowerer
            .model_coordinates
            .get(&model_event_target_key(definition.target))
            .cloned()
            .ok_or(solve::SolveProgramConstructionError::InvalidCallInterface { provenance })?;
        let start = captures.len();
        captures.extend(fallback.leaves);
        fallback_ranges.push(start..captures.len());
    }
    Ok(fallback_ranges)
}

/// Flatten each value type into its scalar leaves, returning the leaf types and
/// the output range that belongs to each value.
fn lower_value_type_outputs<'dae>(
    lowerer: &ExpressionLowerer<'_, '_, 'dae>,
    value_types: &[dae::ValueTypeId<'dae>],
) -> Result<
    (Vec<solve::SolveValueType>, Vec<std::ops::Range<usize>>),
    solve::SolveProgramConstructionError,
> {
    let mut output_types = Vec::new();
    let mut output_ranges = Vec::with_capacity(value_types.len());
    for &value_type in value_types {
        let start = output_types.len();
        output_types.extend(lower_value_type_leaves(
            lowerer.view,
            value_type,
            lowerer.builder.arithmetic(),
        )?);
        output_ranges.push(start..output_types.len());
    }
    Ok((output_types, output_ranges))
}

/// The call interface of an event transaction: coordinate inputs, the full
/// input list, and the output list.
type EventTransactionInterface = (
    Vec<solve::SolveValueType>,
    Vec<solve::SolveValueType>,
    Vec<solve::SolvePureCallOutput>,
);

/// Build the call interface of an event transaction: the coordinate inputs, the
/// full input list (coordinates then one activation per clock), and the outputs
/// (one result per definition then one predicate per assertion).
fn event_transaction_interface<'dae>(
    view: dae::DaeView<'dae>,
    transaction: &EligibleEventTransaction<'dae>,
    coordinate_types: &[(ModelCoordinateKey<'dae>, dae::ValueTypeId<'dae>)],
    assertion_slots: &[AssertionSlot],
    arithmetic: solve::SolveArithmeticProfile,
) -> Result<EventTransactionInterface, solve::SolveProgramConstructionError> {
    let coordinate_inputs = coordinate_types
        .iter()
        .map(|(_, value_type)| lower_primitive_type(view, *value_type, arithmetic))
        .collect::<Result<Vec<_>, _>>()?;
    let mut inputs = coordinate_inputs.clone();
    inputs.extend(std::iter::repeat_n(
        solve::SolveValueType::scalar(solve::SolveScalarType::Boolean),
        transaction.activations.len(),
    ));
    let mut outputs = transaction
        .definitions
        .iter()
        .map(|definition| {
            lower_primitive_type(view, definition.value_type, arithmetic)
                .map(solve::SolvePureCallOutput::result)
        })
        .collect::<Result<Vec<_>, _>>()?;
    outputs.extend(assertion_slots.iter().map(AssertionSlot::output));
    Ok((coordinate_inputs, inputs, outputs))
}

fn activated_assignment_group<'program, 'dae>(
    lowerer: &mut ExpressionLowerer<'_, 'program, 'dae>,
    definitions: &[EligibleEventDefinition<'dae>],
    members: &[usize],
    activation: solve::ProgramRegister<'program>,
    provenance: rumoca_core::Span,
) -> Result<Vec<LoweredValue<'program, 'dae>>, solve::SolveProgramConstructionError> {
    let expressions = members
        .iter()
        .map(|&index| definitions[index].value)
        .collect::<Vec<_>>();
    let pending = lowerer.pending_predicates(expressions.iter().copied())?;
    let (mut captures, environment) =
        lowerer.capture_environment_for(expressions.iter().copied())?;
    let fallback_ranges =
        extend_with_fallback_captures(lowerer, definitions, members, &mut captures, provenance)?;
    let value_types = members
        .iter()
        .map(|&index| definitions[index].value_type)
        .collect::<Vec<_>>();
    let (mut output_types, output_ranges) = lower_value_type_outputs(lowerer, &value_types)?;
    let value_output_count = output_types.len();
    output_types.extend(lowerer.pending_slot_types(&pending));
    let false_slots = pending
        .iter()
        .map(|&slot| lowerer.assertion_slots[slot].clone())
        .collect::<Vec<_>>();
    let context = lowerer.region_context();
    let true_environment = environment.clone();
    let true_context = context.clone();
    let true_pending = pending.clone();
    let results = value_types
        .iter()
        .copied()
        .zip(expressions.iter().copied())
        .collect::<Vec<RegionOutput<'dae>>>();
    let false_ranges = fallback_ranges.clone();
    let destinations = lowerer.builder.conditional(
        activation,
        &captures,
        output_types,
        provenance,
        move |builder, inputs, outputs| {
            lower_region_values(
                builder,
                inputs,
                &[],
                outputs,
                &true_environment,
                &true_context,
                RegionValues {
                    results: &results,
                    pending_predicates: &true_pending,
                    publish_predicates: true,
                    provenance,
                },
            )
        },
        move |builder, inputs, outputs| {
            let mut output = 0usize;
            for range in &false_ranges {
                for input in &inputs[range.clone()] {
                    let value = builder.load(*input, provenance)?;
                    builder.store(outputs[output], value, provenance)?;
                    output += 1;
                }
            }
            for (slot, kind) in outputs[output..].iter().zip(&false_slots) {
                let value = kind.unselected(builder, provenance)?;
                builder.store(*slot, value, provenance)?;
            }
            Ok(())
        },
    )?;
    for (&predicate, value) in pending
        .iter()
        .zip(destinations[value_output_count..].iter().copied())
    {
        lowerer.predicate_values[predicate] = Some(value);
    }
    Ok(value_types
        .into_iter()
        .zip(output_ranges)
        .map(|(value_type, range)| LoweredValue::fixed(value_type, destinations[range].to_vec()))
        .collect())
}

const fn model_event_target_key(target: dae::ModelEventTarget<'_>) -> ModelCoordinateKey<'_> {
    match target {
        dae::ModelEventTarget::DiscreteReal(id) => ModelCoordinateKey::DiscreteReal(id),
        dae::ModelEventTarget::DiscreteValue(id) => ModelCoordinateKey::DiscreteValue(id),
    }
}

pub(in crate::lower) fn lower_model_event_transactions<'dae>(
    view: dae::DaeView<'dae>,
    layout: &LoweredLayout<'dae>,
    clocks: &LoweredClocks<'dae>,
) -> Result<Vec<PendingEventTransaction<'dae>>, LowerError> {
    let mut programs = Vec::new();
    let mut registry = layout.pure_calls.borrow_mut();
    let arithmetic = registry.arithmetic();
    for (_, transaction) in view.model_event_transactions() {
        let provenance = transaction.provenance().span();
        let eligible = eligible_event_transaction(view, transaction).ok_or_else(|| {
                LowerError::non_computable(
                    "model-event transaction requires a final definition for each target under one exact section, periodic, initial or terminal activation",
                    provenance,
                )
            })?;
        let coordinate_types = collect_model_coordinates(view, &eligible, provenance)?;
        let solve_clocks = eligible
            .activations
            .iter()
            .filter_map(|activation| activation.clock())
            .map(|clock| clocks.clock(clock))
            .collect::<Result<Vec<_>, _>>()?;
        let (site, assertions) = registry
            .add_event_transaction_owner(view, &eligible, &coordinate_types, provenance)
            .map_err(|error| error.into_lower_error(provenance))?;
        let assertions = assertions
            .into_iter()
            .map(|registered| {
                let activation =
                    RegionActivation::lower(registered.scope, layout, clocks, provenance)?;
                event_transaction_assertion(view, registered.assertion, activation, provenance)
                    .map(|action| (action, registered.projection))
            })
            .collect::<Result<Vec<_>, _>>()?;
        let inputs = transaction_inputs(
            view,
            layout,
            &coordinate_types,
            &eligible.activations,
            arithmetic,
            provenance,
        )?;
        let targets = transaction_targets(view, layout, &eligible, clocks, arithmetic, provenance)?;
        let provenance_span = provenance
            .require_provenance("model-event transaction")
            .map_err(|error| LowerError::contract(error.to_string(), provenance))?;
        programs.push(PendingEventTransaction {
            site,
            inputs,
            target_variables: targets.iter().map(|target| target.0).collect(),
            same_tick_value_reads: eligible
                .definitions
                .iter()
                .map(|definition| definition.value)
                .collect(),
            targets: targets
                .into_iter()
                .map(|(_, base, value_type, activation)| (base, value_type, activation))
                .collect(),
            producer_owners: Vec::new(),
            assertions,
            statement_count: eligible.statement_count,
            clock_owners: solve_clocks,
            provenance: provenance_span,
        });
    }
    Ok(programs)
}

fn transaction_inputs<'dae>(
    view: dae::DaeView<'dae>,
    layout: &LoweredLayout<'dae>,
    coordinate_types: &[(ModelCoordinateKey<'dae>, dae::ValueTypeId<'dae>)],
    activations: &[RegionActivation<'dae>],
    arithmetic: solve::SolveArithmeticProfile,
    provenance: rumoca_core::Span,
) -> Result<Vec<(solve::ScalarSlot, solve::SolveValueType)>, LowerError> {
    let mut inputs = coordinate_types
        .iter()
        .map(|(key, value_type)| {
            Ok::<_, LowerError>((
                model_coordinate_source(view, layout, *key, provenance)?,
                lower_primitive_type(view, *value_type, arithmetic)
                    .map_err(|error| LowerError::contract(error.to_string(), provenance))?,
            ))
        })
        .collect::<Result<Vec<_>, _>>()?;
    for activation in activations {
        inputs.push((
            solve::scalar_slot_p(activation.parameter(layout, provenance)?),
            solve::SolveValueType::scalar(solve::SolveScalarType::Boolean),
        ));
    }
    Ok(inputs)
}

fn transaction_targets<'dae>(
    view: dae::DaeView<'dae>,
    layout: &LoweredLayout<'dae>,
    transaction: &EligibleEventTransaction<'dae>,
    clocks: &LoweredClocks<'dae>,
    arithmetic: solve::SolveArithmeticProfile,
    provenance: rumoca_core::Span,
) -> Result<
    Vec<(
        dae::VariableId<'dae>,
        solve::ScalarSlot,
        solve::SolveValueType,
        solve::EventTransactionActivation,
    )>,
    LowerError,
> {
    transaction
        .definitions
        .iter()
        .map(|definition| {
            let target = definition.target;
            let variable = view
                .variable_id(target.variable() as usize)
                .ok_or_else(|| {
                    LowerError::contract("transaction target variable is out of bounds", provenance)
                })?;
            Ok((
                variable,
                variable_scalar_slot(layout, target.variable(), 0, provenance)?,
                lower_primitive_type(view, definition.value_type, arithmetic)
                    .map_err(|error| LowerError::contract(error.to_string(), provenance))?,
                RegionActivation::lower(definition.activation, layout, clocks, provenance)?,
            ))
        })
        .collect()
}

fn event_transaction_assertion<'dae>(
    view: dae::DaeView<'dae>,
    assertion: RegisteredAssertion<'dae>,
    activation: solve::EventTransactionActivation,
    provenance: rumoca_core::Span,
) -> Result<solve::SolveEventAction, LowerError> {
    let message = assertion
        .message
        .literal(view)
        .or_else(|| {
            crate::lower::message_text::resolve(
                view,
                assertion.message.expression()?,
                assertion.text_calls.as_deref().unwrap_or_default(),
            )
        })
        .ok_or_else(|| {
            LowerError::non_computable(
                "event-transaction assertion message is not a checked literal String",
                provenance,
            )
        })?;
    Ok(solve::SolveEventAction {
        kind: crate::lower::scalar::action_kind(assertion.level),
        message: solve::SolveEventMessage {
            parts: vec![solve::SolveEventMessagePart::Text(message)],
        },
        span: assertion.provenance.span(),
        origin: assertion.provenance.origin().to_string(),
        clock_owner: activation.periodic_clock(),
        assertion_projection: None,
    })
}

fn eligible_event_transaction<'dae>(
    view: dae::DaeView<'dae>,
    transaction: dae::ModelEventTransactionView<'dae>,
) -> Option<EligibleEventTransaction<'dae>> {
    let steps = transaction.steps();
    let statement_count = steps.len();
    let mut final_values = HashMap::new();
    let mut activations = Vec::new();
    // DAE-C21 issues the trigger for each region in source order. The
    // canonical activations determine the input ABI only (SOLVE-C55).
    let mut regions = Vec::<EventRegion<'dae>>::new();
    for step in steps {
        let activation = match view.condition(step.trigger())?.operation() {
            dae::ConditionOperation::Always => None,
            _ => Some(RegionActivation::from_trigger(view, step.trigger())?),
        };
        if activation.and_then(RegionActivation::clock) != step.clock() {
            return None;
        }
        if let Some(activation) = activation
            && !activations.contains(&activation)
        {
            activations.push(activation);
        }
        if regions
            .last()
            .is_none_or(|last| last.trigger != step.trigger())
        {
            regions.push(EventRegion {
                trigger: step.trigger(),
                activation,
                members: Vec::new(),
            });
        }
        for definition in step.definitions() {
            // The final definition must cover its entire trigger. A later
            // trigger cannot silently erase an earlier trigger's write.
            let key = definition.target().variable();
            let complete = (step.trigger() == step.guard()).then_some(definition);
            if let Some((prior, _)) = final_values.insert(key, (regions.len() - 1, complete))
                && regions[prior].activation != activation
            {
                return None;
            }
        }
    }
    activations.sort_by_key(|activation| match activation {
        RegionActivation::Periodic(clock) => (0, clock.index()),
        RegionActivation::Initial => (1, 0),
        RegionActivation::Terminal(id) => (2, id.index()),
    });
    let definitions = transaction
        .targets()
        .enumerate()
        .map(|(index, target)| {
            let variable = view.variable(view.variable_id(target.variable() as usize)?)?;
            let (position, definition) = final_values.remove(&target.variable())?;
            let definition = definition?;
            let region = regions.get_mut(position)?;
            region.members.push(index);
            (definition.target() == target).then_some(EligibleEventDefinition {
                target,
                value: definition.value(),
                value_type: variable.value_type_id(),
                activation: region.activation,
            })
        })
        .collect::<Option<Vec<_>>>()?;
    Some(EligibleEventTransaction {
        activations,
        regions: regions
            .into_iter()
            .filter(|region| !region.members.is_empty())
            .collect(),
        definitions,
        statement_count,
    })
}

fn collect_model_coordinates<'dae>(
    view: dae::DaeView<'dae>,
    transaction: &EligibleEventTransaction<'dae>,
    provenance: rumoca_core::Span,
) -> Result<Vec<(ModelCoordinateKey<'dae>, dae::ValueTypeId<'dae>)>, LowerError> {
    collect_model_coordinate_types(
        view,
        transaction
            .definitions
            .iter()
            .map(|definition| definition.value),
        transaction.definitions.iter().map(|definition| {
            (
                model_event_target_key(definition.target),
                definition.value_type,
            )
        }),
        provenance,
    )
    .map_err(|_| {
        LowerError::contract(
            "one event-transaction coordinate has incompatible aggregate types",
            provenance,
        )
    })
}

fn terminal_parameter(
    layout: &LoweredLayout<'_>,
    provenance: rumoca_core::Span,
) -> Result<usize, LowerError> {
    layout
        .solve_layout
        .terminal_event_parameter_index
        .ok_or_else(|| LowerError::contract("terminal coordinate has no Solve slot", provenance))
}

fn model_coordinate_source<'dae>(
    view: dae::DaeView<'dae>,
    layout: &LoweredLayout<'dae>,
    coordinate: ModelCoordinateKey<'dae>,
    provenance: rumoca_core::Span,
) -> Result<solve::ScalarSlot, LowerError> {
    match coordinate {
        ModelCoordinateKey::Parameter(id) => {
            variable_scalar_slot(layout, id.index(), 0, provenance)
        }
        ModelCoordinateKey::Input(id) => variable_scalar_slot(layout, id.index(), 0, provenance),
        ModelCoordinateKey::State(id) => variable_scalar_slot(layout, id.index(), 0, provenance),
        ModelCoordinateKey::Algebraic(id) => {
            variable_scalar_slot(layout, id.index(), 0, provenance)
        }
        ModelCoordinateKey::DiscreteReal(id) => {
            variable_scalar_slot(layout, id.index(), 0, provenance)
        }
        ModelCoordinateKey::DiscreteValue(id) => {
            variable_scalar_slot(layout, id.index(), 0, provenance)
        }
        ModelCoordinateKey::PreDiscreteReal(id) => {
            pre_variable_scalar_slot(layout, id.index(), 0, provenance)
        }
        ModelCoordinateKey::PreDiscreteValue(id) => {
            pre_variable_scalar_slot(layout, id.index(), 0, provenance)
        }
        ModelCoordinateKey::PreState(id) => {
            pre_variable_scalar_slot(layout, id.index(), 0, provenance)
        }
        ModelCoordinateKey::PreAlgebraic(id) => {
            pre_variable_scalar_slot(layout, id.index(), 0, provenance)
        }
        ModelCoordinateKey::Time => Ok(solve::ScalarSlot::Time),
        ModelCoordinateKey::ClockInterval(id) => Ok(solve::ScalarSlot::Constant(
            view.periodic_clock(id).period_seconds(),
        )),
        ModelCoordinateKey::Delay(id) => delay_value_scalar_slot(layout, id.index(), 0, provenance),
        ModelCoordinateKey::Previous(id) => {
            previous_value_index(layout, id.index(), 0, provenance).map(solve::scalar_slot_p)
        }
        ModelCoordinateKey::Terminal(_) => {
            terminal_parameter(layout, provenance).map(solve::scalar_slot_p)
        }
        ModelCoordinateKey::Derivative(_) => Err(LowerError::non_computable(
            "an event transaction reads a continuous derivative without an issued refresh input",
            provenance,
        )),
        ModelCoordinateKey::Condition(id) => {
            let activation = RegionActivation::from_trigger(view,id).ok_or_else(|| LowerError::non_computable(
                "an event transaction reads a condition level without an issued condition input",
                provenance,
            ))?;
            activation
                .parameter(layout, provenance)
                .map(solve::scalar_slot_p)
        }
    }
}
