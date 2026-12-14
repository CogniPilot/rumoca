//! Typed structured-region capture and reconstruction.

use std::{collections::HashMap, ops::Range};

use rumoca_ir_dae as dae;
use rumoca_ir_solve as solve;

use super::{
    AssertionSlot, CalleeInterface, EagerScope, ExpressionLowerer, LoweredValue, ModelCoordinateKey,
};

#[derive(Clone)]
pub(super) struct EnvironmentLayout<'dae> {
    pub(super) model_coordinates: Vec<(
        ModelCoordinateKey<'dae>,
        dae::ValueTypeId<'dae>,
        Range<usize>,
    )>,
    pub(super) parameters: Vec<(
        dae::FunctionParameterId<'dae>,
        dae::ValueTypeId<'dae>,
        Range<usize>,
    )>,
    pub(super) values: Vec<(
        dae::FunctionDefinitionId<'dae>,
        dae::ValueTypeId<'dae>,
        Range<usize>,
    )>,
    /// Expression values an enclosing scope already issued: a region reads
    /// them as captures instead of lowering the expression again.
    pub(super) expressions: Vec<(dae::ExprId<'dae>, dae::ValueTypeId<'dae>, Range<usize>)>,
    pub(super) fold_parameters: Vec<(
        dae::FunctionFoldId<'dae>,
        u32,
        dae::ValueTypeId<'dae>,
        Range<usize>,
    )>,
    pub(super) binders: Vec<((u32, u32), Range<usize>)>,
    /// Parameters that may arrive absent and the range of the region's state
    /// inputs holding their assigned states (#686).
    pub(super) assigned_parameters: Vec<(dae::FunctionParameterId<'dae>, Range<usize>)>,
}

#[derive(Clone)]
pub(super) struct RegionContext<'dae> {
    pub(super) view: dae::DaeView<'dae>,
    pub(super) homotopy: super::eager_scope::HomotopyMode,
    pub(super) selected_calls: super::zero_products::SelectedCalls<'dae>,
    pub(super) callees: std::sync::Arc<HashMap<dae::ExprId<'dae>, CalleeInterface<'dae>>>,
    pub(super) predicate_ranges: std::sync::Arc<HashMap<dae::ExprId<'dae>, Range<usize>>>,
    pub(super) assertion_slots: std::sync::Arc<[AssertionSlot]>,
    pub(super) direct_assertion_count: usize,
    pub(super) direct_assertions: std::sync::Arc<[super::RegisteredAssertion<'dae>]>,
    pub(super) assertion_output_base: usize,
    pub(super) loop_statements:
        std::sync::Arc<HashMap<dae::FunctionFoldId<'dae>, super::assertions::LoopStatements<'dae>>>,
    pub(super) conditional_statements: std::sync::Arc<
        HashMap<dae::FunctionConditionalId<'dae>, super::assertions::ConditionalStatements<'dae>>,
    >,
    pub(super) checked_reads: std::sync::Arc<HashMap<dae::ExprId<'dae>, usize>>,
}

/// One value a region publishes, paired with the type the target it lands on
/// declares.
///
/// The region's output slots are typed from those declarations, so a branch
/// value only becomes a region output after it is taken to that type. Carrying
/// the pair as one value is what makes the two impossible to separate: there is
/// no expression here that some caller could publish without its target type.
pub(super) type RegionOutput<'dae> = (dae::ValueTypeId<'dae>, dae::ExprId<'dae>);

pub(super) struct RegionValues<'borrow, 'dae> {
    pub(super) results: &'borrow [RegionOutput<'dae>],
    pub(super) pending_predicates: &'borrow [usize],
    /// Publish the predicates the region computed instead of the inactive cells:
    /// an event transaction commits on its own assertion predicates.
    pub(super) publish_predicates: bool,
    pub(super) provenance: rumoca_core::Span,
}

/// One structured region's assignment chain: the guarded arms and the
/// fallback the region assigns through.
///
/// `conditions` guard the parallel `branches`, `fallback` is the arm taken
/// when none of them holds, `value_types` fixes the result type every arm must
/// produce, and `pending` are the guard indices whose predicates are still to
/// be published. The chain is consumed arm by arm, so it is owned rather than
/// borrowed.
pub(super) struct RegionAssignmentChain<'dae> {
    pub(super) value_types: Vec<dae::ValueTypeId<'dae>>,
    pub(super) conditions: Vec<dae::ExprId<'dae>>,
    pub(super) branches: Vec<Vec<dae::ExprId<'dae>>>,
    pub(super) fallback: Vec<dae::ExprId<'dae>>,
    pub(super) pending: Vec<usize>,
    pub(super) provenance: rumoca_core::Span,
}

pub(super) struct RegionConditional<'dae> {
    pub(super) value_type: dae::ValueTypeId<'dae>,
    pub(super) operands: Vec<dae::ExprId<'dae>>,
    pub(super) pending: Vec<usize>,
    pub(super) provenance: rumoca_core::Span,
}

pub(super) fn function_value_type<'dae>(
    view: dae::DaeView<'dae>,
    value: dae::FunctionValueId<'dae>,
    provenance: rumoca_core::Span,
) -> Result<dae::ValueTypeId<'dae>, solve::SolveProgramConstructionError> {
    view.function(value.function())
        .and_then(|function| {
            function
                .values()
                .find(|candidate| candidate.id() == value)
                .map(|candidate| candidate.value_type())
        })
        .ok_or(solve::SolveProgramConstructionError::InvalidCallInterface { provenance })
}

pub(super) fn lower_region_values<'program, 'dae>(
    builder: &mut solve::TypedProgramBuilder<'program>,
    inputs: &[solve::ProgramSlot<'program>],
    states: &[solve::ProgramAssignedState<'program>],
    outputs: &[solve::ProgramSlot<'program>],
    environment: &EnvironmentLayout<'dae>,
    context: &RegionContext<'dae>,
    region: RegionValues<'_, 'dae>,
) -> Result<(), solve::SolveProgramConstructionError> {
    let RegionValues {
        results,
        pending_predicates,
        publish_predicates,
        provenance,
    } = region;
    let mut lowerer = load_region_lowerer(builder, inputs, environment, context, provenance)?;
    bind_region_states(&mut lowerer, environment, states, provenance)?;
    lowerer.plan_eager_demand(results.iter().map(|(_, expression)| *expression));
    let mut values = Vec::new();
    for (value_type, expression) in results {
        // Publishing at the target's declared type is the same rule the
        // in-order statement path applies; a correlated group's branch is just
        // that definition's right-hand side evaluated under a condition. The
        // region's output slot was typed from that declaration, so the branch
        // value has to reach it as that type - an Integer branch under a Real
        // target converts here, exactly as the ordinary statement would.
        let value = lowerer.expression(*expression)?;
        let value = lowerer.coerce_value(value, *value_type, provenance)?;
        values.extend(value.leaves);
    }
    for slot in pending_predicates {
        let predicate = if publish_predicates {
            lowerer.published_slot(*slot, provenance)?
        } else {
            lowerer.inactive_slot(*slot, provenance)?
        };
        values.push(predicate);
    }
    if values.len() != outputs.len() {
        return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
    }
    for (output, value) in outputs.iter().zip(values) {
        lowerer.builder.store(*output, value, provenance)?;
    }
    Ok(())
}

pub(super) fn load_region_lowerer<'builder, 'program, 'dae>(
    builder: &'builder mut solve::TypedProgramBuilder<'program>,
    inputs: &[solve::ProgramSlot<'program>],
    environment: &EnvironmentLayout<'dae>,
    context: &RegionContext<'dae>,
    provenance: rumoca_core::Span,
) -> Result<ExpressionLowerer<'builder, 'program, 'dae>, solve::SolveProgramConstructionError> {
    let loaded = inputs
        .iter()
        .map(|input| builder.load(*input, provenance))
        .collect::<Result<Vec<_>, _>>()?;
    let parameters = environment
        .parameters
        .iter()
        .map(|(id, value_type, range)| (*id, loaded_value(&loaded, *value_type, range.clone())))
        .collect();
    let model_coordinates = environment
        .model_coordinates
        .iter()
        .map(|(key, value_type, range)| (*key, loaded_value(&loaded, *value_type, range.clone())))
        .collect();
    let function_values = environment
        .values
        .iter()
        .map(|(id, value_type, range)| (*id, loaded_value(&loaded, *value_type, range.clone())))
        .collect();
    let cache = environment
        .expressions
        .iter()
        .map(|(id, value_type, range)| (*id, loaded_value(&loaded, *value_type, range.clone())))
        .collect();
    let fold_parameters = environment
        .fold_parameters
        .iter()
        .map(|(fold, carried, value_type, range)| {
            (
                (*fold, *carried),
                loaded_value(&loaded, *value_type, range.clone()),
            )
        })
        .collect();
    let binders = environment
        .binders
        .iter()
        .map(|(binder, range)| {
            let [register] = &loaded[range.clone()] else {
                unreachable!("checked binder capture owns one scalar register")
            };
            (*binder, *register)
        })
        .collect();
    Ok(ExpressionLowerer {
        view: context.view,
        builder,
        model_coordinates,
        parameters,
        function_values,
        fold_parameters,
        fold_values: HashMap::new(),
        binders,
        callees: context.callees.clone(),
        predicate_ranges: context.predicate_ranges.clone(),
        cache,
        call_values: HashMap::new(),
        call_runtime_tensors: HashMap::new(),
        call_states: HashMap::new(),
        predicate_values: vec![None; context.assertion_slots.len()],
        assertion_slots: context.assertion_slots.clone(),
        next_direct_assertion: 0,
        direct_assertion_count: context.direct_assertion_count,
        direct_assertions: context.direct_assertions.clone(),
        assertion_output_base: context.assertion_output_base,
        loop_statements: context.loop_statements.clone(),
        conditional_statements: context.conditional_statements.clone(),
        assigned_values: HashMap::new(),
        carried_results: Default::default(),
        parameter_states: HashMap::new(),
        checked_reads: context.checked_reads.clone(),
        deferred_results: Vec::new(),
        totality: HashMap::new(),
        zero_coefficients: Default::default(),
        selected_values: Default::default(),
        selected_calls: context.selected_calls.clone(),
        implied_guards: Vec::new(),
        eager: EagerScope::with_homotopy(context.homotopy),
    })
}

fn loaded_value<'program, 'dae>(
    loaded: &[solve::ProgramRegister<'program>],
    value_type: dae::ValueTypeId<'dae>,
    range: std::ops::Range<usize>,
) -> LoweredValue<'program, 'dae> {
    LoweredValue::fixed(value_type, loaded[range].to_vec())
}

/// The end of a transparent `elseif` guard: its decision `taken`, then the
/// captures exactly as the guard was entered with them.
pub(super) fn transparent_guard<'program>(
    builder: &mut solve::TypedProgramBuilder<'program>,
    inputs: &[solve::ProgramSlot<'program>],
    outputs: &[solve::ProgramSlot<'program>],
    taken: solve::ProgramRegister<'program>,
    provenance: rumoca_core::Span,
) -> Result<(), solve::SolveProgramConstructionError> {
    let (decision, threaded) = outputs
        .split_first()
        .ok_or(solve::SolveProgramConstructionError::InvalidRegion { provenance })?;
    builder.store(*decision, taken, provenance)?;
    for (input, output) in inputs.iter().zip(threaded) {
        let value = builder.load(*input, provenance)?;
        builder.store(*output, value, provenance)?;
    }
    Ok(())
}

/// A stateless conditional region computing `region`.
pub(super) fn value_region<'dae>(
    (environment, context): (EnvironmentLayout<'dae>, RegionContext<'dae>),
    region: RegionConditional<'dae>,
) -> impl for<'r> FnOnce(
    &mut solve::TypedProgramBuilder<'r>,
    &[solve::ProgramSlot<'r>],
    &[solve::ProgramSlot<'r>],
) -> Result<(), solve::SolveProgramConstructionError> {
    move |builder, inputs, outputs| {
        lower_region_conditional(
            builder,
            inputs,
            &[],
            outputs,
            &environment,
            &context,
            region,
        )
    }
}

pub(super) fn lower_region_conditional<'program, 'dae>(
    builder: &mut solve::TypedProgramBuilder<'program>,
    inputs: &[solve::ProgramSlot<'program>],
    states: &[solve::ProgramAssignedState<'program>],
    outputs: &[solve::ProgramSlot<'program>],
    environment: &EnvironmentLayout<'dae>,
    context: &RegionContext<'dae>,
    region: RegionConditional<'dae>,
) -> Result<(), solve::SolveProgramConstructionError> {
    let RegionConditional {
        value_type,
        operands,
        pending,
        provenance,
    } = region;
    let mut lowerer = load_region_lowerer(builder, inputs, environment, context, provenance)?;
    bind_region_states(&mut lowerer, environment, states, provenance)?;
    lowerer.plan_eager_demand(operands.first().copied());
    let value = if let [fallback] = operands.as_slice() {
        lowerer.expression(*fallback)?
    } else {
        lowerer.conditional(value_type, &operands, provenance)?
    };
    let value = lowerer.coerce_value(value, value_type, provenance)?;
    let mut values = value.leaves;
    for slot in pending {
        let predicate = lowerer.inactive_slot(slot, provenance)?;
        values.push(predicate);
    }
    if values.len() != outputs.len() {
        return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
    }
    for (output, source) in outputs.iter().zip(values) {
        lowerer.builder.store(*output, source, provenance)?;
    }
    Ok(())
}

pub(super) fn lower_region_assignment_chain<'program, 'dae>(
    builder: &mut solve::TypedProgramBuilder<'program>,
    inputs: &[solve::ProgramSlot<'program>],
    states: &[solve::ProgramAssignedState<'program>],
    outputs: &[solve::ProgramSlot<'program>],
    environment: &EnvironmentLayout<'dae>,
    context: &RegionContext<'dae>,
    chain: RegionAssignmentChain<'dae>,
) -> Result<(), solve::SolveProgramConstructionError> {
    let RegionAssignmentChain {
        value_types,
        conditions,
        branches,
        fallback,
        pending,
        provenance,
    } = chain;
    if conditions.is_empty() {
        if value_types.len() != fallback.len() {
            return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
        }
        let results = value_types
            .into_iter()
            .zip(fallback)
            .collect::<Vec<RegionOutput<'dae>>>();
        return lower_region_values(
            builder,
            inputs,
            states,
            outputs,
            environment,
            context,
            RegionValues {
                results: &results,
                pending_predicates: &pending,
                publish_predicates: false,
                provenance,
            },
        );
    }
    let mut lowerer = load_region_lowerer(builder, inputs, environment, context, provenance)?;
    bind_region_states(&mut lowerer, environment, states, provenance)?;
    let values = lowerer.assignment_conditional_chain(
        &value_types,
        &conditions,
        &branches,
        &fallback,
        &pending,
        provenance,
    )?;
    if values.len() != outputs.len() {
        return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
    }
    for (output, value) in outputs.iter().zip(values) {
        lowerer.builder.store(*output, value, provenance)?;
    }
    Ok(())
}

/// Bind the assigned states a region received to the parameters its
/// environment captured them for. A region built without state inputs binds
/// none, so a checked read inside it fails construction instead of reading.
fn bind_region_states<'program, 'dae>(
    lowerer: &mut ExpressionLowerer<'_, 'program, 'dae>,
    environment: &EnvironmentLayout<'dae>,
    states: &[solve::ProgramAssignedState<'program>],
    provenance: rumoca_core::Span,
) -> Result<(), solve::SolveProgramConstructionError> {
    if states.is_empty() {
        return Ok(());
    }
    for (parameter, range) in &environment.assigned_parameters {
        let held = states
            .get(range.clone())
            .ok_or(solve::SolveProgramConstructionError::InvalidRegion { provenance })?;
        lowerer.parameter_states.insert(*parameter, held.to_vec());
    }
    Ok(())
}

impl<'dae> ExpressionLowerer<'_, '_, 'dae> {
    /// A region shares the immutable metadata issued for its enclosing owner.
    pub(super) fn region_context(&self) -> RegionContext<'dae> {
        RegionContext {
            view: self.view,
            homotopy: self.eager.homotopy,
            selected_calls: self.selected_calls.clone(),
            callees: self.callees.clone(),
            predicate_ranges: self.predicate_ranges.clone(),
            assertion_slots: self.assertion_slots.clone(),
            direct_assertion_count: self.direct_assertion_count,
            direct_assertions: self.direct_assertions.clone(),
            assertion_output_base: self.assertion_output_base,
            loop_statements: self.loop_statements.clone(),
            conditional_statements: self.conditional_statements.clone(),
            checked_reads: self.checked_reads.clone(),
        }
    }
}
