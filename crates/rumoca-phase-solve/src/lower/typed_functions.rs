//! Single-source DAE pure-function lowering into the checked typed vocabulary.

mod assertion_statements;
mod assigned_lowering;
mod assigned_sources;
pub use assigned_sources::FunctionAssertionMessage;
mod assertions;
mod calls;
mod captures;
mod carried_states;
mod constant_aggregates;
mod eager_scope;
mod error;
pub use error::CallLoweringError;
mod expression_owner;
use eager_scope::EagerScope;
mod family_owner;
mod folds;
pub(crate) mod formal_stages;
mod implied_guards;
mod indexed_slices;
mod indexed_values;
mod integer_power;
mod model_calls;
mod model_coordinates;
pub(in crate::lower) mod model_events;
mod native;
mod nominal_table;
mod record_fills;
mod recursive_groups;
mod regions;
mod registration;
mod runtime_tensors;
mod scalar_expansion;
mod scoped_conditionals;
mod slice_windows;
mod tensor;
mod total_conditionals;
mod value_types;
mod zero_products;
use value_types::FunctionResultsLayout;

use assertions::{assertion_conditions, nested_calls};
pub(crate) use expression_owner::ExactExpressionForm;
pub(crate) use family_owner::AlgebraicFamilyForm;
use model_coordinates::ModelCoordinateKey;
pub(super) use model_events::lower_model_event_transactions;
use regions::{
    EnvironmentLayout, RegionAssignmentChain, RegionConditional, RegionContext, RegionValues,
    function_value_type, load_region_lowerer, lower_region_assignment_chain,
    lower_region_conditional, lower_region_values, value_region,
};
use registration::register_call;
pub(crate) use scalar_expansion::{
    expressions_hold_inexact_integer, holds_assertion_or_loop, is_scalar_expandable,
};
pub(crate) use value_types::is_text_value;
pub(in crate::lower) use value_types::omits_numeric_input;
use value_types::{lower_primitive_type, lower_value_type_leaves, record_field_leaf_range};

use std::{
    collections::{BTreeSet, HashMap},
    num::NonZeroU64,
    ops::Range,
};

use crate::lower::dae_faults::FaultMemo;
use rumoca_ir_dae as dae;
use rumoca_ir_solve as solve;

/// Construction-owned inventory of exact pure DAE call frames demanded by
/// Solve consumers.
///
/// Registration happens at the DAE expression boundary, before a consumer can
/// emit a projection. It never scans, hashes, or reconstructs an already
/// lowered scalar program. Nested owners are issued before their caller, so
/// the resulting table is finite and topological by construction, except
/// that the members of one SOLVE-C62 recursive group are issued together.
pub(crate) struct PureCallRegistry<'dae> {
    table: solve::SolvePureCallTableBuilder,
    identities: CallRegistration<'dae>,
}

impl<'dae> PureCallRegistry<'dae> {
    pub(crate) fn new() -> Self {
        Self::with_arithmetic(arithmetic_profile())
    }

    pub(crate) fn with_arithmetic(arithmetic: solve::SolveArithmeticProfile) -> Self {
        Self {
            table: solve::SolvePureCallTable::builder(arithmetic),
            identities: CallRegistration::new(None),
        }
    }

    pub(crate) fn arithmetic(&self) -> solve::SolveArithmeticProfile {
        self.table.arithmetic()
    }

    pub(crate) fn assertions_always_pass(&self, site: &solve::SolvePureCallSite) -> bool {
        self.table.assertions_always_pass(site)
    }

    pub(crate) fn register_root(
        &mut self,
        view: dae::DaeView<'dae>,
        call: dae::ExprId<'dae>,
    ) -> Result<RegisteredCall<'dae>, CallLoweringError> {
        let arithmetic = self.arithmetic();
        register_call(
            &mut self.table,
            view,
            call,
            None,
            arithmetic,
            &mut self.identities,
            &mut Vec::new(),
        )
    }

    pub(crate) fn finish(&mut self) -> solve::SolvePureCallTable {
        let replacement = solve::SolvePureCallTable::builder(self.arithmetic());
        self.identities = CallRegistration::new(None);
        std::mem::replace(&mut self.table, replacement).finish()
    }
}

/// Lower one exact pure Modelica call occurrence and its finite nested graph.
///
/// This is the first cutover slice of SOLVE-C51/C52. Structured statements,
/// records, and the remaining tensor families extend this implementation; no
/// consumer may introduce a second DAE function lowerer while those
/// capabilities are added here.
#[cfg(test)]
pub(super) fn lower_exact_call<'dae>(
    view: dae::DaeView<'dae>,
    call: dae::ExprId<'dae>,
    identity: solve::SolvePureCallIdentity,
) -> Result<solve::SolvePureCallTable, CallLoweringError> {
    let arithmetic = arithmetic_profile();
    let mut table = solve::SolvePureCallTable::builder(arithmetic);
    let mut identities = CallRegistration::new(Some(identity));
    register_call(
        &mut table,
        view,
        call,
        Some(identity),
        arithmetic,
        &mut identities,
        &mut Vec::new(),
    )?;
    Ok(table.finish())
}

/// One issued pure-call owner together with its checked call site.
#[derive(Clone)]
pub(crate) struct RegisteredCall<'dae> {
    pub(crate) callee: CalleeInterface<'dae>,
    pub(crate) site: solve::SolvePureCallSite,
}

/// The owner interface a caller body lowers a call against. A SOLVE-C62
/// recursive group member has it before the group, and so its site, exists.
#[derive(Clone)]
pub(crate) struct CalleeInterface<'dae> {
    pub(crate) owner: solve::SolvePureCallOwnerId,
    pub(crate) result_layout: std::sync::Arc<FunctionResultsLayout<'dae>>,
    pub(crate) result_leaf_count: usize,
    /// Every call-scoped assertion output after the result leaves, in owner
    /// output order: the owner's own predicates, its own message values, then
    /// each nested call's complete slot tuple.
    pub(crate) assertion_slots: std::sync::Arc<[AssertionSlot]>,
    pub(crate) assertions: std::sync::Arc<[RegisteredAssertion<'dae>]>,
    /// Whether an invocation can enter a SOLVE-C62 recursive group, whose
    /// body no caller may expand in place.
    pub(crate) recursive: bool,
    /// Whether this function and every function it transitively calls reads
    /// only Integer values scalar row storage holds exactly and converts no
    /// Real to an Integer, derived once when the owner is registered.
    pub(crate) scalar_storable: bool,
    /// Bounds on input formals that account for every possible index fault
    /// in a straight-line helper, including the helpers it calls.
    index_checks: assertion_statements::ParameterChecks<'dae>,
    /// Which result leaves the owner returns as assigned states (#686); empty
    /// for every owner that carries none.
    pub(crate) carried: std::sync::Arc<carried_states::CarriedStates<'dae>>,
}

/// One call-scoped assertion output of a pure-call owner.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum AssertionSlot {
    /// The Boolean condition of one assertion reached by the invocation.
    Predicate { level: dae::AssertionLevel },
    /// One scalar an assertion message converts to text, evaluated in the
    /// frame of the function that declares that assertion. `predicate` is
    /// the backward distance to that assertion's predicate slot, which slot
    /// tuples keep when they are concatenated.
    MessageValue {
        value_type: solve::SolveValueType,
        predicate: usize,
    },
}

impl AssertionSlot {
    fn value_type(&self) -> solve::SolveValueType {
        match self {
            Self::Predicate { .. } => {
                solve::SolveValueType::scalar(solve::SolveScalarType::Boolean)
            }
            Self::MessageValue { value_type, .. } => value_type.clone(),
        }
    }

    fn output(&self) -> solve::SolvePureCallOutput {
        match self {
            Self::Predicate { level } => {
                solve::SolvePureCallOutput::assertion_predicate_at_level(match level {
                    dae::AssertionLevel::Error => solve::SolveAssertionLevel::Error,
                    dae::AssertionLevel::Warning => solve::SolveAssertionLevel::Warning,
                })
            }
            Self::MessageValue {
                value_type,
                predicate,
            } => {
                solve::SolvePureCallOutput::assertion_message_value(value_type.clone(), *predicate)
            }
        }
    }

    /// The value a slot holds when its assertion lies in a branch the
    /// invocation does not select: a satisfied predicate, and a message value
    /// that is never rendered because that predicate cannot fail.
    fn unselected<'program>(
        &self,
        builder: &mut solve::TypedProgramBuilder<'program>,
        provenance: rumoca_core::Span,
    ) -> Result<solve::ProgramRegister<'program>, solve::SolveProgramConstructionError> {
        let value = match self {
            Self::Predicate { .. } => solve::SolveValue::boolean(true),
            Self::MessageValue { value_type, .. } => match value_type.element_type() {
                solve::SolveScalarType::Real { .. } => {
                    solve::SolveValue::real(builder.arithmetic(), 0.0)
                }
                solve::SolveScalarType::Integer(_) => {
                    solve::SolveValue::integer(builder.arithmetic(), 0).map_err(|_| {
                        solve::SolveProgramConstructionError::InvalidCallOutput { provenance }
                    })?
                }
                solve::SolveScalarType::Boolean => solve::SolveValue::boolean(false),
            },
        };
        builder.constant(value, provenance)
    }
}

#[derive(Clone)]
pub(crate) struct RegisteredAssertion<'dae> {
    pub(crate) predicate_output: usize,
    pub(crate) message: FunctionAssertionMessage<'dae>,
    /// The inner-to-outer call path of a message reading a String input.
    /// The shared function body does not bind the root invocation.
    pub(crate) text_calls: Option<std::sync::Arc<[dae::ExprId<'dae>]>>,
    /// Owner output carrying each converted message value, keyed by the value
    /// expression the message converts.
    pub(crate) message_values: std::sync::Arc<[(dae::ExprId<'dae>, usize)]>,
    pub(crate) level: dae::AssertionLevel,
    pub(crate) provenance: dae::DaeProvenance,
}

#[derive(Clone)]
struct LoweredValue<'program, 'dae> {
    value_type: dae::ValueTypeId<'dae>,
    leaves: Vec<solve::ProgramRegister<'program>>,
    runtime_tensors: Vec<solve::ProgramRuntimeTensor<'program>>,
}

impl<'program, 'dae> LoweredValue<'program, 'dae> {
    /// A value with a zero extent: it holds no scalar, so it holds no leaf
    /// (the rule [`lower_value_type_leaves`] applies to interfaces).
    fn empty(value_type: dae::ValueTypeId<'dae>) -> Self {
        Self::fixed(value_type, Vec::new())
    }

    fn fixed(
        value_type: dae::ValueTypeId<'dae>,
        leaves: Vec<solve::ProgramRegister<'program>>,
    ) -> Self {
        Self {
            value_type,
            leaves,
            runtime_tensors: Vec::new(),
        }
    }

    fn scalar(
        value_type: dae::ValueTypeId<'dae>,
        register: solve::ProgramRegister<'program>,
    ) -> Self {
        Self::fixed(value_type, vec![register])
    }

    fn only_runtime_tensor(
        &self,
        provenance: rumoca_core::Span,
    ) -> Result<solve::ProgramRuntimeTensor<'program>, solve::SolveProgramConstructionError> {
        let ([], [tensor]) = (self.leaves.as_slice(), self.runtime_tensors.as_slice()) else {
            return Err(solve::SolveProgramConstructionError::InvalidCallInterface { provenance });
        };
        Ok(*tensor)
    }

    fn only_register(
        &self,
        provenance: rumoca_core::Span,
    ) -> Result<solve::ProgramRegister<'program>, solve::SolveProgramConstructionError> {
        let ([register], []) = (self.leaves.as_slice(), self.runtime_tensors.as_slice()) else {
            return Err(solve::SolveProgramConstructionError::InvalidCallInterface { provenance });
        };
        Ok(*register)
    }
}

struct CallRegistration<'dae> {
    reserved: Option<solve::SolvePureCallIdentity>,
    next: u64,
    calls: HashMap<dae::ExprId<'dae>, RegisteredCall<'dae>>,
    checked_bodies: HashMap<registration::CallBodyKey<'dae>, RegisteredCall<'dae>>,
    /// SOLVE-C70 owners, keyed by the DAE family they lower.
    families: HashMap<dae::ContinuousFamilyId<'dae>, solve::SolvePureCallSite>,
    expressions: HashMap<dae::ExprId<'dae>, expression_owner::RegisteredExactExpression<'dae>>,
    selected_calls: HashMap<dae::ExprId<'dae>, zero_products::SelectedCall<'dae>>,
    /// Functions whose call SCC was already examined for a SOLVE-C62 group.
    examined_functions: std::collections::HashSet<dae::FunctionId<'dae>>,
    /// What each function contributes to every owner of it, derived once.
    function_facts: HashMap<dae::FunctionId<'dae>, std::rc::Rc<registration::FunctionFacts<'dae>>>,
}

impl CallRegistration<'_> {
    fn new(reserved: Option<solve::SolvePureCallIdentity>) -> Self {
        Self {
            reserved,
            next: 1,
            calls: HashMap::new(),
            checked_bodies: HashMap::new(),
            families: HashMap::new(),
            expressions: HashMap::new(),
            selected_calls: HashMap::new(),
            examined_functions: std::collections::HashSet::new(),
            function_facts: HashMap::new(),
        }
    }

    fn issue(
        &mut self,
        provenance: rumoca_core::Span,
    ) -> Result<solve::SolvePureCallIdentity, solve::SolveProgramConstructionError> {
        loop {
            let value = NonZeroU64::new(self.next)
                .ok_or(solve::SolveProgramConstructionError::IdentityOverflow { provenance })?;
            self.next = self
                .next
                .checked_add(1)
                .ok_or(solve::SolveProgramConstructionError::IdentityOverflow { provenance })?;
            let identity = solve::SolvePureCallIdentity::issued(value);
            if Some(identity) != self.reserved {
                return Ok(identity);
            }
        }
    }
}

pub(crate) const fn arithmetic_profile() -> solve::SolveArithmeticProfile {
    solve::SolveArithmeticProfile::BINARY64
}

struct ExpressionLowerer<'builder, 'program, 'dae> {
    view: dae::DaeView<'dae>,
    builder: &'builder mut solve::TypedProgramBuilder<'program>,
    model_coordinates: HashMap<ModelCoordinateKey<'dae>, LoweredValue<'program, 'dae>>,
    parameters: HashMap<dae::FunctionParameterId<'dae>, LoweredValue<'program, 'dae>>,
    /// Values of the function's construction-issued SSA definitions.
    ///
    /// The key is the definition identity the DAE issued, not the assigned
    /// value alone: one function value owns a distinct definition for every
    /// redefinition, for a loop's entry parameter, and for a loop's output.
    /// Keying by definition is what lets a read name the exact reaching
    /// definition, so a demand that arrives before its defining statement was
    /// lowered resolves that definition instead of an unrelated live value.
    function_values: HashMap<dae::FunctionDefinitionId<'dae>, LoweredValue<'program, 'dae>>,
    /// Exact DAE assignment-group membership for demand-ordered definitions.
    fold_parameters: HashMap<(dae::FunctionFoldId<'dae>, u32), LoweredValue<'program, 'dae>>,
    fold_values: HashMap<dae::FunctionFoldId<'dae>, Vec<LoweredValue<'program, 'dae>>>,
    binders: HashMap<(u32, u32), solve::ProgramRegister<'program>>,
    callees: std::sync::Arc<HashMap<dae::ExprId<'dae>, CalleeInterface<'dae>>>,
    predicate_ranges: std::sync::Arc<HashMap<dae::ExprId<'dae>, Range<usize>>>,
    cache: HashMap<dae::ExprId<'dae>, LoweredValue<'program, 'dae>>,
    call_values: HashMap<dae::ExprId<'dae>, Vec<solve::ProgramRegister<'program>>>,
    call_runtime_tensors: HashMap<dae::ExprId<'dae>, Vec<solve::ProgramRuntimeTensor<'program>>>,
    /// The assigned states each issued call returned (#686), in its owner's
    /// state-output order; empty for an owner that carries none.
    call_states: HashMap<dae::ExprId<'dae>, Vec<solve::ProgramAssignedState<'program>>>,
    predicate_values: Vec<Option<solve::ProgramRegister<'program>>>,
    /// Earlier error assertions visible at entry to a nested statement region.
    enclosing_assertions: Option<solve::ProgramRegister<'program>>,
    /// Kind of each entry of `predicate_values`, in owner output order.
    assertion_slots: std::sync::Arc<[AssertionSlot]>,
    next_direct_assertion: usize,
    direct_assertion_count: usize,
    direct_assertions: std::sync::Arc<[RegisteredAssertion<'dae>]>,
    assertion_output_base: usize,
    loop_statements:
        std::sync::Arc<HashMap<dae::FunctionFoldId<'dae>, assertions::LoopStatements<'dae>>>,
    conditional_statements: std::sync::Arc<
        HashMap<dae::FunctionConditionalId<'dae>, assertions::ConditionalStatements<'dae>>,
    >,
    assigned_values: HashMap<
        (dae::FunctionConditionalId<'dae>, dae::FunctionValueId<'dae>),
        Vec<solve::ProgramAssignedState<'program>>,
    >,
    /// The owner's carried states (#686): a `CarryAssigned` stores its
    /// value's states into the state outputs named here.
    carried_results: std::sync::Arc<carried_states::CarriedStates<'dae>>,
    /// The states of each parameter that may arrive absent (#686), one per
    /// leaf: its reads go through them, checked or forwarded.
    parameter_states:
        HashMap<dae::FunctionParameterId<'dae>, Vec<solve::ProgramAssignedState<'program>>>,
    /// Assertion slots settled on the path that performs each checked read.
    checked_reads: std::sync::Arc<HashMap<dae::ExprId<'dae>, usize>>,
    /// Result definitions whose record assembles a carried field: the owner
    /// stores their other fields after the body, never the whole record.
    deferred_results: Vec<dae::FunctionDefinitionId<'dae>>,
    /// Whether each expression evaluates without failure or effect (see
    /// `total_conditionals`).
    totality: FaultMemo<'dae>,
    zero_coefficients: rumoca_eval_dae::ZeroCoefficients<'dae>,
    selected_values: zero_products::SelectedValues<'program, 'dae>,
    selected_calls: zero_products::SelectedCalls<'dae>,
    /// The tests the early-exit predicate of the fold whose body this is names. A
    /// conditional statement whose guard consists of them is always taken.
    implied_guards: Vec<dae::ExprId<'dae>>,
    /// Eagerly demanded calls and correlated conditionals not yet issued.
    eager: EagerScope<'dae>,
}

impl<'builder, 'program, 'dae> ExpressionLowerer<'builder, 'program, 'dae> {
    /// A lowerer for an owner body over captured model coordinates alone: no
    /// function parameters, definitions, folds, or nested calls.
    fn for_model_coordinates(
        view: dae::DaeView<'dae>,
        builder: &'builder mut solve::TypedProgramBuilder<'program>,
        model_coordinates: HashMap<ModelCoordinateKey<'dae>, LoweredValue<'program, 'dae>>,
    ) -> Self {
        Self {
            view,
            builder,
            model_coordinates,
            parameters: HashMap::new(),
            function_values: HashMap::new(),
            fold_parameters: HashMap::new(),
            fold_values: HashMap::new(),
            binders: HashMap::new(),
            callees: Default::default(),
            predicate_ranges: Default::default(),
            cache: HashMap::new(),
            call_values: HashMap::new(),
            call_runtime_tensors: HashMap::new(),
            call_states: HashMap::new(),
            predicate_values: Vec::new(),
            enclosing_assertions: None,
            assertion_slots: std::sync::Arc::from([]),
            next_direct_assertion: 0,
            direct_assertion_count: 0,
            direct_assertions: std::sync::Arc::from([]),
            assertion_output_base: 0,
            loop_statements: Default::default(),
            conditional_statements: Default::default(),
            assigned_values: HashMap::new(),
            carried_results: Default::default(),
            parameter_states: HashMap::new(),
            checked_reads: std::sync::Arc::default(),
            deferred_results: Vec::new(),
            totality: HashMap::new(),
            zero_coefficients: Default::default(),
            selected_values: Default::default(),
            selected_calls: Default::default(),
            implied_guards: Vec::new(),
            eager: EagerScope::default(),
        }
    }
}

impl<'program, 'dae> ExpressionLowerer<'_, 'program, 'dae> {
    /// Value one definition holds, at the type its target declares.
    ///
    /// DAE assignment compatibility admits an Integer right-hand side under a
    /// Real target, so the right-hand side's own type is not the type of the
    /// definition. Consumers read the definition through the target's declared
    /// type, which makes the declared type the only correct type to store: this
    /// is the single place that turns a right-hand side into a definition
    /// value, so a demand-ordered capture and an in-order statement always
    /// agree.
    ///
    /// Every demand for a definition's value reaches it through the one
    /// memoizing resolver, `function_definition_value`: the in-order
    /// `Assignment` statement arm, the reverse-demand capture path, and a
    /// fold's entry value all call that resolver, so one definition owns one
    /// value at one type no matter which demand arrives first. A correlated
    /// conditional group applies the same rule at its region-output boundary,
    /// where a branch value is taken to its target's declared type before it
    /// becomes a region output. Each of those four demands is pinned by its own
    /// regression in `tests.rs` - the ordinary-statement, reverse-demand
    /// capture, fold-carry, and correlated-branch coercion tests - so bypassing
    /// this rule at any one of them turns a test red on its own.
    fn definition_value(
        &mut self,
        definition: dae::FunctionDefinitionView<'dae>,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let value = self.expression(definition.rhs())?;
        let target_type = function_value_type(
            self.view,
            definition.target(),
            definition.provenance().span(),
        )?;
        self.coerce_value(value, target_type, definition.provenance().span())
    }

    // SPEC_0021: Exception - exhaustive dispatch over function statement variants.
    #[allow(clippy::excessive_nesting)]
    fn statements(
        &mut self,
        statements: impl Iterator<Item = dae::FunctionStatementView<'dae>>,
    ) -> Result<(), solve::SolveProgramConstructionError> {
        // MLS 3.7 §8.3.7: a failed error-level assertion aborts the call, so a
        // later out-of-range subscript must not be reported in its place. Only
        // that doomed case changes (see `gated_function_definition_value`); a
        // body without such a subscript after an assertion lowers as before.
        let mut gate = assertion_statements::AssertionGate::default();
        for statement in statements {
            match statement {
                dae::FunctionStatementView::RequireAssigned {
                    conditional,
                    value,
                    definition,
                    provenance,
                } => {
                    self.require_assigned_statement(
                        conditional,
                        value,
                        definition,
                        provenance.span(),
                    )?;
                }
                dae::FunctionStatementView::CarryAssigned {
                    conditional,
                    value,
                    provenance,
                    ..
                } => {
                    self.carry_assigned_statement(conditional.id(), value, provenance.span())?;
                }
                dae::FunctionStatementView::Conditional { conditional } => {
                    self.with_statement_guard(
                        &mut gate,
                        conditional.declaration().span(),
                        |this| this.scoped_conditional(conditional),
                    )?;
                }
                dae::FunctionStatementView::Assignment { definition } => {
                    self.gated_function_definition_value(definition, &mut gate)?;
                }
                // Admission rejects ordered procedures before issuing a pure body.
                dae::FunctionStatementView::Procedure { provenance, .. } => {
                    return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                        provenance: provenance.span(),
                    });
                }
                dae::FunctionStatementView::AssignmentGroup { definitions, .. } => {
                    for definition in definitions.iter() {
                        self.gated_function_definition_value(definition, &mut gate)?;
                    }
                }
                dae::FunctionStatementView::Assertion {
                    condition,
                    level,
                    provenance,
                    ..
                } => {
                    let index = self.next_direct_assertion;
                    self.assertion_statement(condition, provenance.span())?;
                    if level == dae::AssertionLevel::Error {
                        self.extend_assertion_gate(&mut gate, index, provenance.span())?;
                    }
                }
                dae::FunctionStatementView::For {
                    fold, provenance, ..
                } => {
                    let values =
                        self.with_statement_guard(&mut gate, provenance.span(), |this| {
                            this.function_fold(fold, provenance.span())
                        })?;
                    if let Some(source) = self.loop_statements.get(&fold) {
                        if self.next_direct_assertion != source.assertions.start {
                            return Err(solve::SolveProgramConstructionError::InvalidCallOutput {
                                provenance: provenance.span(),
                            });
                        }
                        self.next_direct_assertion = source.assertions.end;
                    }
                    let fold = self
                        .view
                        .function_fold(fold)
                        .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
                    if fold.output_values().len() != values.len() {
                        return Err(solve::SolveProgramConstructionError::InvalidCallOutput {
                            provenance: provenance.span(),
                        });
                    }
                    // The loop's exit value of each carried target belongs to
                    // the output definition the fold issued, not to the
                    // in-body definitions that produced it.
                    self.function_values.extend(
                        fold.output_values()
                            .iter()
                            .map(|definition| definition.id())
                            .zip(values),
                    );
                }
            }
        }
        Ok(())
    }

    fn conditional(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        operands: &[dae::ExprId<'dae>],
        provenance: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        if operands.len() < 3 || operands.len().is_multiple_of(2) {
            return Err(solve::SolveProgramConstructionError::InvalidRegion { provenance });
        }
        if let Some(value) = self.total_conditional(value_type, operands, provenance)? {
            return Ok(value);
        }
        let condition = self.expression(operands[0])?.only_register(provenance)?;
        let pending = self.pending_predicates(operands[1..].iter().copied())?;
        let mut output_types =
            lower_value_type_leaves(self.view, value_type, self.builder.arithmetic())?;
        let value_leaf_count = output_types.len();
        output_types.extend(self.pending_slot_types(&pending));
        let (captures, environment) =
            self.capture_environment_for(operands[1..].iter().copied())?;
        let context = self.region_context();
        let true_environment = environment.clone();
        let true_context = context.clone();
        let true_operands = vec![operands[1]];
        let false_operands = operands[2..].to_vec();
        let true_pending = pending.clone();
        let false_pending = pending.clone();
        let states = self.state_captures(&environment, provenance)?;
        if states.is_empty() && operands.len() > 3 {
            let destinations = self.conditional_arms(
                condition,
                &captures,
                (&environment, &context),
                output_types,
                (value_type, operands, &pending),
                provenance,
            )?;
            return self.settle_conditional(
                value_type,
                destinations,
                (value_leaf_count, pending),
                provenance,
            );
        }
        let destinations = self.conditional_with_states(
            condition,
            (&captures, &states),
            output_types,
            provenance,
            (
                move |builder: &mut solve::TypedProgramBuilder<'_>,
                      inputs: &[solve::ProgramSlot<'_>],
                      states: &[solve::ProgramAssignedState<'_>],
                      outputs: &[solve::ProgramSlot<'_>]| {
                    lower_region_conditional(
                        builder,
                        inputs,
                        states,
                        outputs,
                        &true_environment,
                        &true_context,
                        RegionConditional {
                            value_type,
                            operands: true_operands,
                            pending: true_pending,
                            provenance,
                        },
                    )
                },
                move |builder: &mut solve::TypedProgramBuilder<'_>,
                      inputs: &[solve::ProgramSlot<'_>],
                      states: &[solve::ProgramAssignedState<'_>],
                      outputs: &[solve::ProgramSlot<'_>]| {
                    lower_region_conditional(
                        builder,
                        inputs,
                        states,
                        outputs,
                        &environment,
                        &context,
                        RegionConditional {
                            value_type,
                            operands: false_operands,
                            pending: false_pending,
                            provenance,
                        },
                    )
                },
            ),
        )?;
        self.settle_conditional(
            value_type,
            destinations,
            (value_leaf_count, pending),
            provenance,
        )
    }

    /// `if c then v elseif c1 then v1 .. else w` over stateless captures as
    /// one conditional: each `elseif` condition is the transparent guard of
    /// its arm, lowered only when every earlier test failed.
    fn conditional_arms(
        &mut self,
        condition: solve::ProgramRegister<'program>,
        captures: &[solve::ProgramRegister<'program>],
        (environment, context): (&EnvironmentLayout<'dae>, &RegionContext<'dae>),
        output_types: Vec<solve::SolveValueType>,
        (value_type, operands, pending): (dae::ValueTypeId<'dae>, &[dae::ExprId<'dae>], &[usize]),
        provenance: rumoca_core::Span,
    ) -> Result<Vec<solve::ProgramRegister<'program>>, solve::SolveProgramConstructionError> {
        let region_of = |operand| {
            value_region(
                (environment.clone(), context.clone()),
                RegionConditional {
                    value_type,
                    operands: vec![operand],
                    pending: pending.to_vec(),
                    provenance,
                },
            )
        };
        let (last, chain) = operands
            .split_last()
            .ok_or(solve::SolveProgramConstructionError::InvalidRegion { provenance })?;
        let arms = chain[2..]
            .as_chunks::<2>()
            .0
            .iter()
            .map(|arm| {
                let (test, environment, context) = (arm[0], environment.clone(), context.clone());
                self.builder.conditional_arm(
                    captures,
                    // The guard only decides: it rebinds no capture.
                    &[],
                    output_types.clone(),
                    provenance,
                    move |builder, inputs, outputs| {
                        // As the nested false region it replaces did, the
                        // guard plans the demand its condition roots.
                        let mut lowerer = load_region_lowerer(
                            builder,
                            inputs,
                            &environment,
                            &context,
                            provenance,
                        )?;
                        lowerer.plan_eager_demand(Some(test));
                        let taken = lowerer.expression(test)?.only_register(provenance)?;
                        outputs.decide(lowerer.builder, taken, provenance)
                    },
                    region_of(arm[1]),
                )
            })
            .collect::<Result<Vec<_>, _>>()?;
        self.builder.conditional_chain(
            condition,
            captures,
            (arms, output_types),
            provenance,
            region_of(chain[1]),
            region_of(*last),
        )
    }

    /// Record a conditional's pending assertion slots as unselected and
    /// return its value leaves.
    fn settle_conditional(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        destinations: Vec<solve::ProgramRegister<'program>>,
        (value_leaf_count, pending): (usize, Vec<usize>),
        provenance: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        self.publish_inactive_assertions(&pending, provenance)?;
        Ok(LoweredValue::fixed(
            value_type,
            destinations[..value_leaf_count].to_vec(),
        ))
    }

    fn publish_inactive_assertions(
        &mut self,
        assertions: &[usize],
        provenance: rumoca_core::Span,
    ) -> Result<(), solve::SolveProgramConstructionError> {
        for slot in assertions {
            let value = self.inactive_slot(*slot, provenance)?;
            let published = self
                .predicate_values
                .get_mut(*slot)
                .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance })?;
            if published.replace(value).is_some() {
                return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
            }
        }
        Ok(())
    }

    fn coerce_value(
        &mut self,
        mut value: LoweredValue<'program, 'dae>,
        target: dae::ValueTypeId<'dae>,
        provenance: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        if value.value_type == target {
            return Ok(value);
        }
        let source_type = self
            .view
            .value_type(value.value_type)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        let target_type = self
            .view
            .value_type(target)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        if source_type == target_type {
            value.value_type = target;
            return Ok(value);
        }
        if source_type.runtime_axes().is_some() || target_type.runtime_axes().is_some() {
            return self.constrain_runtime_tensor(value, target, target_type, provenance);
        }
        if !source_type.is_record()
            && !target_type.is_record()
            && source_type.dimensions() == target_type.dimensions()
            && target_type.scalar_type() == dae::ScalarType::Real
            && matches!(
                source_type.scalar_type(),
                dae::ScalarType::Integer | dae::ScalarType::Enumeration
            )
        {
            // A zero-size array holds no scalar to convert (MLS 3.7 §10.4).
            if source_type.dimensions().contains(&0) {
                return Ok(LoweredValue::empty(target));
            }
            let register = value.only_register(provenance)?;
            value.leaves = vec![self.builder.convert(
                solve::SolveConversionOperator::IntegerToReal,
                register,
                provenance,
            )?];
            value.value_type = target;
            return Ok(value);
        }
        Err(solve::SolveProgramConstructionError::TypeMismatch { provenance })
    }

    /// Output types of the pending assertion slots a region publishes.
    fn pending_slot_types(&self, pending: &[usize]) -> Vec<solve::SolveValueType> {
        pending
            .iter()
            .map(|&slot| self.assertion_slots[slot].value_type())
            .collect()
    }

    /// The value a region publishes for one pending assertion slot: the value
    /// its branch produced, or the unselected value when the branch reaches
    /// no call that owns the slot.
    fn published_slot(
        &mut self,
        slot: usize,
        provenance: rumoca_core::Span,
    ) -> Result<solve::ProgramRegister<'program>, solve::SolveProgramConstructionError> {
        if let Some(value) = self.predicate_values.get(slot).copied().flatten() {
            return Ok(value);
        }
        self.inactive_slot(slot, provenance)
    }

    /// Nested diagnostics travel through the invocation observer. A region's
    /// normal result carries only the construction-issued inactive cells.
    fn inactive_slot(
        &mut self,
        slot: usize,
        provenance: rumoca_core::Span,
    ) -> Result<solve::ProgramRegister<'program>, solve::SolveProgramConstructionError> {
        let kind = self
            .assertion_slots
            .get(slot)
            .cloned()
            .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance })?;
        kind.unselected(self.builder, provenance)
    }

    /// The assertion slots `expressions` would settle that no value in this
    /// scope settled yet, once the demanded calls among them are issued here
    /// (a region over `expressions` publishes only the slots still open).
    fn pending_predicates(
        &mut self,
        expressions: impl IntoIterator<Item = dae::ExprId<'dae>> + Clone,
    ) -> Result<Vec<usize>, solve::SolveProgramConstructionError> {
        self.issue_demanded_calls(&mut dae::ExpressionTraversal::new(), expressions.clone())?;
        Ok(self.unissued_assertion_slots(expressions))
    }

    /// Source statement discovery gathers slots without evaluating a call.
    fn unissued_assertion_slots(
        &self,
        expressions: impl IntoIterator<Item = dae::ExprId<'dae>>,
    ) -> Vec<usize> {
        let mut pending = BTreeSet::new();
        for root in expressions {
            dae::for_each_expression_pruned(self.view, root, |id, node| {
                self.visit_pending_predicates(id, node, &mut pending)
            });
        }
        pending.into_iter().collect()
    }

    fn visit_pending_predicates(
        &self,
        id: dae::ExprId<'dae>,
        node: dae::ExpressionView<'dae>,
        pending: &mut BTreeSet<usize>,
    ) -> bool {
        let is_open = |&slot: &usize| self.predicate_values.get(slot).is_some_and(Option::is_none);
        match node.operation() {
            // Captured definitions already ran their producer in the
            // enclosing scope, including any assertions on that path.
            dae::ExpressionOperation::FunctionValue { definition, .. }
            | dae::ExpressionOperation::FunctionConditionalOutput { definition, .. }
            | dae::ExpressionOperation::FunctionFoldOutput { definition, .. }
                if self.function_values.contains_key(&definition.id()) =>
            {
                return false;
            }
            // A checked read settles its own slot.
            dae::ExpressionOperation::AssignedParameter { checked: true, .. }
            | dae::ExpressionOperation::Index { .. } => {
                pending.extend(self.checked_reads.get(&id).copied().filter(is_open));
            }
            dae::ExpressionOperation::Call { owner, .. } => {
                pending.extend(
                    self.predicate_ranges
                        .get(&owner)
                        .cloned()
                        .into_iter()
                        .flatten()
                        .filter(is_open),
                );
            }
            _ => {}
        }
        true
    }

    fn assignment_conditional_chain(
        &mut self,
        value_types: &[dae::ValueTypeId<'dae>],
        conditions: &[dae::ExprId<'dae>],
        branches: &[Vec<dae::ExprId<'dae>>],
        fallback: &[dae::ExprId<'dae>],
        pending: &[usize],
        provenance: rumoca_core::Span,
    ) -> Result<Vec<solve::ProgramRegister<'program>>, solve::SolveProgramConstructionError> {
        let (Some(condition_expression), Some(branch)) = (conditions.first(), branches.first())
        else {
            return Err(solve::SolveProgramConstructionError::InvalidRegion { provenance });
        };
        // Every arm of the chain publishes the same correlated tuple, so each
        // arm owes exactly one value per declared target. Proving that here
        // makes the value/target pairing below total for the whole recursion.
        if branches
            .iter()
            .any(|branch| branch.len() != value_types.len())
            || fallback.len() != value_types.len()
        {
            return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
        }
        let condition = self
            .expression(*condition_expression)?
            .only_register(provenance)?;
        // The calls the condition reaches run in this scope before either arm,
        // so the assertion slots they settle are published from here; the arms
        // publish only the slots still pending.
        let all_pending = pending;
        let pending = &self.still_pending(all_pending);
        let mut output_types = Vec::new();
        for value_type in value_types {
            output_types.extend(lower_value_type_leaves(
                self.view,
                *value_type,
                self.builder.arithmetic(),
            )?);
        }
        output_types.extend(self.pending_slot_types(pending));
        let capture_roots = conditions[1..]
            .iter()
            .copied()
            .chain(branches.iter().flatten().copied())
            .chain(fallback.iter().copied());
        let (captures, environment) = self.capture_environment_for(capture_roots)?;
        let context = self.region_context();
        let true_environment = environment.clone();
        let true_context = context.clone();
        let true_branch = value_types
            .iter()
            .copied()
            .zip(branch.iter().copied())
            .collect::<Vec<_>>();
        let true_pending = pending.to_vec();
        let false_pending = pending.to_vec();
        let false_value_types = value_types.to_vec();
        let false_conditions = conditions[1..].to_vec();
        let false_branches = branches[1..].to_vec();
        let false_fallback = fallback.to_vec();
        let states = self.state_captures(&environment, provenance)?;
        let destinations = self.conditional_with_states(
            condition,
            (&captures, &states),
            output_types,
            provenance,
            (
                move |builder: &mut solve::TypedProgramBuilder<'_>,
                      inputs: &[solve::ProgramSlot<'_>],
                      states: &[solve::ProgramAssignedState<'_>],
                      outputs: &[solve::ProgramSlot<'_>]| {
                    lower_region_values(
                        builder,
                        inputs,
                        states,
                        outputs,
                        &true_environment,
                        &true_context,
                        RegionValues {
                            results: &true_branch,
                            pending_predicates: &true_pending,
                            publish_predicates: false,
                            provenance,
                        },
                    )
                },
                move |builder: &mut solve::TypedProgramBuilder<'_>,
                      inputs: &[solve::ProgramSlot<'_>],
                      states: &[solve::ProgramAssignedState<'_>],
                      outputs: &[solve::ProgramSlot<'_>]| {
                    lower_region_assignment_chain(
                        builder,
                        inputs,
                        states,
                        outputs,
                        &environment,
                        &context,
                        RegionAssignmentChain {
                            value_types: false_value_types,
                            conditions: false_conditions,
                            branches: false_branches,
                            fallback: false_fallback,
                            pending: false_pending,
                            provenance,
                        },
                    )
                },
            ),
        )?;
        self.publish_chain_slots(&destinations, all_pending, pending, provenance)
    }

    /// The slots of `pending` no call of this scope has settled yet.
    fn still_pending(&self, pending: &[usize]) -> Vec<usize> {
        pending
            .iter()
            .copied()
            .filter(|slot| {
                self.predicate_values
                    .get(*slot)
                    .is_some_and(Option::is_none)
            })
            .collect()
    }

    /// A chain's values followed by every slot of `all_pending`: the arms'
    /// value for a slot they published, and this scope's value for a slot its
    /// condition settled.
    fn publish_chain_slots(
        &mut self,
        destinations: &[solve::ProgramRegister<'program>],
        all_pending: &[usize],
        regional_slots: &[usize],
        provenance: rumoca_core::Span,
    ) -> Result<Vec<solve::ProgramRegister<'program>>, solve::SolveProgramConstructionError> {
        let value_count = destinations.len() - regional_slots.len();
        let mut published = destinations[..value_count].to_vec();
        for slot in all_pending {
            let value = if regional_slots.contains(slot) {
                Some(self.inactive_slot(*slot, provenance)?)
            } else {
                self.predicate_values.get(*slot).copied().flatten()
            };
            published.push(
                value.ok_or(solve::SolveProgramConstructionError::InvalidCallOutput {
                    provenance,
                })?,
            );
        }
        Ok(published)
    }

    /// The values of one correlated conditional tuple, lowered as one region
    /// pair: every target shares the conditions, and so shares the values its
    /// arms compute once.
    ///
    /// Sibling if-expressions with the same conditions reach this shared
    /// expression-region constructor. Ordered function statements have their
    /// separate canonical lexical owner.
    fn correlated_conditional_values(
        &mut self,
        value_types: &[dae::ValueTypeId<'dae>],
        conditions: &[dae::ExprId<'dae>],
        branches: &[Vec<dae::ExprId<'dae>>],
        fallback: &[dae::ExprId<'dae>],
        at: rumoca_core::Span,
    ) -> Result<Vec<LoweredValue<'program, 'dae>>, solve::SolveProgramConstructionError> {
        let pending = self.pending_predicates(
            conditions
                .iter()
                .copied()
                .chain(branches.iter().flatten().copied())
                .chain(fallback.iter().copied()),
        )?;
        let mut value_ranges = Vec::with_capacity(value_types.len());
        let mut value_leaf_count = 0;
        for value_type in value_types {
            let leaves =
                lower_value_type_leaves(self.view, *value_type, self.builder.arithmetic())?;
            value_ranges.push((
                *value_type,
                value_leaf_count..value_leaf_count + leaves.len(),
            ));
            value_leaf_count += leaves.len();
        }
        let destinations = self.assignment_conditional_chain(
            value_types,
            conditions,
            branches,
            fallback,
            &pending,
            at,
        )?;
        for (slot, predicate) in pending
            .into_iter()
            .zip(destinations[value_leaf_count..].iter().copied())
        {
            let value = self.predicate_values.get_mut(slot).ok_or(
                solve::SolveProgramConstructionError::InvalidCallOutput { provenance: at },
            )?;
            // A slot the chain's first condition settled in this scope comes
            // back as the value this scope already holds.
            match value {
                Some(existing) if *existing == predicate => {}
                Some(_) => {
                    return Err(solve::SolveProgramConstructionError::InvalidCallOutput {
                        provenance: at,
                    });
                }
                None => *value = Some(predicate),
            }
        }
        Ok(value_ranges
            .into_iter()
            .map(|(value_type, range)| {
                LoweredValue::fixed(value_type, destinations[range].to_vec())
            })
            .collect())
    }

    // SPEC_0021: Exception - exhaustive typed dispatch over expression operation variants.
    #[allow(clippy::too_many_lines)]
    fn expression(
        &mut self,
        expression: dae::ExprId<'dae>,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        if let Some(value) = self.cache.get(&expression).cloned() {
            return Ok(value);
        }
        let node = self
            .view
            .expression(expression)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        let at = node.provenance().span();
        if let Some(operand) = self.eager.projection.operand(self.view, node) {
            let value = self.expression(operand)?;
            return self.coerce_value(value, node.value_type_id(), at);
        }
        let value = match node.operation() {
            dae::ExpressionOperation::Literal(value) => {
                self.literal(value, node.value_type_id(), at)?
            }
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::FunctionParameter(
                parameter,
            )) => self.parameters.get(&parameter).cloned().ok_or(
                solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at },
            )?,
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Binder(binder)) => {
                let register = self
                    .binders
                    .get(&(binder.domain().index(), binder.ordinal()))
                    .copied()
                    .ok_or(solve::SolveProgramConstructionError::InvalidCallInterface {
                        provenance: at,
                    })?;
                LoweredValue::scalar(node.value_type_id(), register)
            }
            dae::ExpressionOperation::Coordinate(coordinate) => {
                let key = ModelCoordinateKey::from_view(coordinate).ok_or(
                    solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at },
                )?;
                self.model_coordinates.get(&key).cloned().ok_or(
                    solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at },
                )?
            }
            dae::ExpressionOperation::Unary { operator, operand } => {
                let operand = self.expression(operand)?;
                if operand.leaves.is_empty() && self.is_zero_size(node.value_type_id())? {
                    return Ok(LoweredValue::empty(node.value_type_id()));
                }
                let register = operand.only_register(at)?;
                let result = self.unary_register(operator, register, at)?;
                LoweredValue::scalar(node.value_type_id(), result)
            }
            dae::ExpressionOperation::Binary { operator, lhs, rhs } => {
                self.binary(node.value_type_id(), operator, lhs, rhs, at)?
            }
            dae::ExpressionOperation::Conditional(operands) => {
                self.lower_group_of(expression)?;
                if let Some(value) = self.cache.get(&expression).cloned() {
                    return Ok(value);
                }
                self.conditional(
                    node.value_type_id(),
                    &operands.iter().collect::<Vec<_>>(),
                    at,
                )?
            }
            dae::ExpressionOperation::Builtin { builtin, arguments } => {
                self.builtin(node.value_type_id(), builtin, arguments, at)?
            }
            dae::ExpressionOperation::Call {
                owner,
                output,
                arguments,
                ..
            } => self.call(owner, expression, output, arguments, at)?,
            dae::ExpressionOperation::Record(arguments) => {
                self.record(node.value_type_id(), arguments, at)?
            }
            dae::ExpressionOperation::Array(arguments) => {
                self.array(node.value_type_id(), arguments, at)?
            }
            dae::ExpressionOperation::Range(range) => {
                self.range(node.value_type_id(), range, at)?
            }
            dae::ExpressionOperation::Field { base, field } => {
                self.field(node.value_type_id(), base, field, at)?
            }
            dae::ExpressionOperation::Comprehension { domain, body } => {
                self.comprehension(node.value_type_id(), domain, body, at)?
            }
            dae::ExpressionOperation::ArrayUpdate {
                base,
                value,
                subscripts,
            } => self.array_update(node.value_type_id(), base, value, subscripts, at)?,
            dae::ExpressionOperation::Index { base, subscripts } => {
                if self.is_zero_size(node.value_type_id())? {
                    // A zero-size slice holds no leaf; its base is still
                    // lowered so a call inside it keeps its evaluation.
                    self.expression(base)?;
                    LoweredValue::empty(node.value_type_id())
                } else if let Some(value) = self.guarded_region_index(expression, node, at)? {
                    value
                } else if let Some(&slot) = self.checked_reads.get(&expression) {
                    self.empty_index(slot, node.value_type_id(), base, subscripts, at)?
                } else {
                    self.index(node.value_type_id(), base, subscripts, at)?
                }
            }
            dae::ExpressionOperation::FunctionValue { definition, .. } => {
                self.function_definition_value(definition)?
            }
            dae::ExpressionOperation::FunctionConditionalOutput { definition, .. } => {
                self.function_values.get(&definition.id()).cloned().ok_or(
                    solve::SolveProgramConstructionError::InvalidCallOutput { provenance: at },
                )?
            }
            dae::ExpressionOperation::FunctionFoldParameter { fold, carried, .. } => {
                self.fold_parameters.get(&(fold, carried)).cloned().ok_or(
                    solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at },
                )?
            }
            dae::ExpressionOperation::FunctionFoldOutput { fold, carried, .. } => self
                .function_fold(fold, at)?
                .get(carried as usize)
                .cloned()
                .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput {
                    provenance: at,
                })?,
            // An unchecked forward has no value of its own: only a call
            // argument consumes it, through the callee's state inputs.
            dae::ExpressionOperation::AssignedParameter {
                parameter,
                checked: true,
            } => self.checked_parameter_read(expression, parameter, node.value_type_id(), at)?,
            _ => {
                return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                    provenance: at,
                });
            }
        };
        self.cache.insert(expression, value.clone());
        Ok(value)
    }

    /// Whether `value_type` has a zero extent (MLS 3.7 §10.1), so a value of it
    /// holds no scalar and lowers to no leaf.
    fn is_zero_size(
        &self,
        value_type: dae::ValueTypeId<'dae>,
    ) -> Result<bool, solve::SolveProgramConstructionError> {
        Ok(self
            .view
            .value_type(value_type)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
            .dimensions()
            .contains(&0))
    }

    fn record(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        arguments: dae::ExpressionOperands<'dae>,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let mut value = LoweredValue::empty(value_type);
        let record = self
            .view
            .value_type(value_type)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        if !record.is_record() || record.record_field_count() != arguments.len() {
            return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                provenance: at,
            });
        }
        for (ordinal, argument) in arguments.iter().enumerate() {
            let (_, field_type) = self.view.record_field(value_type, ordinal).ok_or(
                solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at },
            )?;
            if is_text_value(
                self.view
                    .value_type(field_type)
                    .ok_or(solve::SolveProgramConstructionError::WireMismatch)?,
            ) {
                // A text field occupies no leaf, so its value is not lowered.
                continue;
            }
            let field = self.expression(argument)?;
            let field = self.coerce_value(field, field_type, at)?;
            value.leaves.extend(field.leaves);
            value.runtime_tensors.extend(field.runtime_tensors);
        }
        self.check_value_leaf_counts(&value, at)?;
        Ok(value)
    }

    fn array(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        arguments: dae::ExpressionOperands<'dae>,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let dimensions = self
            .view
            .value_type(value_type)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
            .dimensions()
            .to_vec();
        // MLS 3.6 §10.4: a zero-size array constructor holds no scalars, so it
        // holds no leaf either. It is the value `lower_value_type_leaves`
        // already types as empty; constructing an aggregate for it would demand
        // an element that does not exist.
        if dimensions.contains(&0) {
            return Ok(LoweredValue::fixed(value_type, Vec::new()));
        }
        let elements = arguments
            .iter()
            .map(|argument| self.expression(argument))
            .collect::<Result<Vec<_>, _>>()?;
        let Some(first) = elements.first() else {
            return Err(solve::SolveProgramConstructionError::InvalidAggregate { provenance: at });
        };
        if elements
            .iter()
            .any(|element| element.leaves.len() != first.leaves.len())
        {
            return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                provenance: at,
            });
        }
        let expected = lower_value_type_leaves(self.view, value_type, self.builder.arithmetic())?;
        if expected.len() != first.leaves.len() {
            return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                provenance: at,
            });
        }
        let mut leaves = Vec::with_capacity(expected.len());
        for (ordinal, leaf_type) in expected.iter().enumerate() {
            let element_dimensions = leaf_type
                .dimensions()
                .get(1..)
                .ok_or(solve::SolveProgramConstructionError::InvalidAggregate { provenance: at })?;
            let element_type = if element_dimensions.is_empty() {
                solve::SolveValueType::scalar(leaf_type.element_type())
            } else {
                solve::SolveValueType::tensor(leaf_type.element_type(), element_dimensions.to_vec())
                    .map_err(|_| solve::SolveProgramConstructionError::InvalidAggregate {
                        provenance: at,
                    })?
            };
            let field_elements = elements
                .iter()
                .map(|element| {
                    self.builder
                        .coerce_to(element.leaves[ordinal], &element_type, at)
                })
                .collect::<Result<Vec<_>, _>>()?;
            leaves.push(self.builder.construct_aggregate(
                &field_elements,
                leaf_type.dimensions().to_vec(),
                at,
            )?);
        }
        Ok(LoweredValue::fixed(value_type, leaves))
    }

    /// MLS 3.7 §10.4.3: `start : step : stop` is the Integer vector of its
    /// elements. The checked DAE keeps the bounds as Integer literals, so the
    /// vector is one aggregate of constants, as an array constructor of the
    /// same literals would be.
    fn range(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        range: dae::RangeView<'dae>,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        if self.is_zero_size(value_type)? {
            return Ok(LoweredValue::empty(value_type));
        }
        let invalid = || solve::SolveProgramConstructionError::InvalidAggregate { provenance: at };
        let expected = lower_value_type_leaves(self.view, value_type, self.builder.arithmetic())?;
        let [leaf_type] = expected.as_slice() else {
            return Err(invalid());
        };
        let [count] = leaf_type.dimensions() else {
            return Err(invalid());
        };
        if range.element_count() != Some(*count) {
            return Err(invalid());
        }
        let element_type = solve::SolveValueType::scalar(leaf_type.element_type());
        let (start, step) = (range.start().value(), range.effective_step());
        let mut elements = Vec::new();
        // The checked count keeps every element between `start` and `stop`.
        for ordinal in 0..i64::from(*count) {
            let element = start + ordinal * step;
            let value =
                solve::SolveValue::integer(self.builder.arithmetic(), element).map_err(|_| {
                    solve::SolveProgramConstructionError::ProfileMismatch { provenance: at }
                })?;
            let register = self.builder.constant(value, at)?;
            elements.push(self.builder.coerce_to(register, &element_type, at)?);
        }
        let leaf =
            self.builder
                .construct_aggregate(&elements, leaf_type.dimensions().to_vec(), at)?;
        Ok(LoweredValue::fixed(value_type, vec![leaf]))
    }

    fn field(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        base: dae::ExprId<'dae>,
        field: u32,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        if let Some(value) = self.carried_call_field(value_type, base, field, at)? {
            return Ok(value);
        }
        let base_value = self.expression(base)?;
        let (range, runtime_range) = value_types::record_field_value_ranges(
            self.view,
            base_value.value_type,
            field as usize,
            self.builder.arithmetic(),
        )?;
        let leaves = base_value
            .leaves
            .get(range)
            .ok_or(solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at })?
            .to_vec();
        let runtime_tensors = base_value
            .runtime_tensors
            .get(runtime_range)
            .ok_or(solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at })?
            .to_vec();
        let value = LoweredValue {
            value_type,
            leaves,
            runtime_tensors,
        };
        self.check_value_leaf_counts(&value, at)?;
        Ok(value)
    }

    fn comprehension(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        domain_id: dae::DomainId<'dae>,
        body: dae::ExprId<'dae>,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        // A zero-size comprehension holds no scalar, so it holds no leaf.
        if self.is_zero_size(value_type)? {
            return Ok(LoweredValue::empty(value_type));
        }
        let body_node = self
            .view
            .expression(body)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        let domain = self
            .view
            .domain(domain_id)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
            .structured()
            .clone();
        if body_node.binder_domain().is_some() {
            let leaves = self.mapped_leaves(body, domain_id, domain, at)?;
            return Ok(LoweredValue::fixed(value_type, leaves));
        }
        let body_value = self.expression(body)?;
        if body_value.leaves.len() != 1 {
            return self.filled_record_comprehension(
                (value_type, body_node.value_type_id()),
                &domain,
                body_value,
                at,
            );
        }
        let value = body_value.only_register(at)?;
        if !body_node.value_type().dimensions().is_empty() {
            let body_type = lower_primitive_type(
                self.view,
                body_node.value_type_id(),
                self.builder.arithmetic(),
            )?;
            let result = self.builder.map(
                domain,
                &[value],
                body_type,
                at,
                |builder, captures, _, output| {
                    let value = builder.load(captures[0], at)?;
                    builder.store(output, value, at)
                },
            )?;
            return Ok(LoweredValue::scalar(value_type, result));
        }
        let dimensions = self
            .view
            .value_type(value_type)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
            .dimensions()
            .to_vec();
        let result = self.builder.fill(value, dimensions, at)?;
        Ok(LoweredValue::scalar(value_type, result))
    }

    fn load_domain_binders(
        &mut self,
        domain: dae::DomainId<'dae>,
        binders: &[solve::ProgramSlot<'program>],
        at: rumoca_core::Span,
    ) -> Result<(), solve::SolveProgramConstructionError> {
        for (ordinal, &binder) in binders.iter().enumerate() {
            let register = self.builder.load(binder, at)?;
            let ordinal = u32::try_from(ordinal).map_err(|_| {
                solve::SolveProgramConstructionError::IdentityOverflow { provenance: at }
            })?;
            self.binders.insert((domain.index(), ordinal), register);
        }
        Ok(())
    }

    fn mapped_expression(
        &mut self,
        body: dae::ExprId<'dae>,
        domain_id: dae::DomainId<'dae>,
        domain: rumoca_core::StructuredIndexDomain,
        at: rumoca_core::Span,
    ) -> Result<solve::ProgramRegister<'program>, solve::SolveProgramConstructionError> {
        let [leaf] = self
            .mapped_leaves(body, domain_id, domain, at)?
            .try_into()
            .map_err(|_| solve::SolveProgramConstructionError::InvalidMap { provenance: at })?;
        Ok(leaf)
    }

    /// A record-valued comprehension yields the struct of arrays of its
    /// fields. Independent leaves use compact maps. Checks need one ordered
    /// iteration over the whole record.
    fn mapped_leaves(
        &mut self,
        body: dae::ExprId<'dae>,
        domain_id: dae::DomainId<'dae>,
        domain: rumoca_core::StructuredIndexDomain,
        at: rumoca_core::Span,
    ) -> Result<Vec<solve::ProgramRegister<'program>>, solve::SolveProgramConstructionError> {
        let body_types = lower_value_type_leaves(
            self.view,
            self.view
                .expression(body)
                .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
                .value_type_id(),
            self.builder.arithmetic(),
        )?;
        if body_types.is_empty() {
            return Err(solve::SolveProgramConstructionError::InvalidMap { provenance: at });
        }
        let function = self
            .view
            .expression(body)
            .and_then(|node| node.function_scope());
        self.issue_constant_aggregates([body], function)?;
        let (captures, environment) = self.capture_environment_for([body])?;
        // A read of an enclosing definition captures the issued value and
        // observes any predicates its producer settled in the enclosing scope.
        let assertions = self.fold_assertion_slots(&[body], None, at)?;
        if !assertions.is_empty() {
            // A Map can replay its body for different leaves and for AD.
            // A Fold evaluates every result and its checks together once.
            let context = self.region_context();
            let leaves = self.builder.collect_fold(
                &domain,
                &captures,
                &body_types,
                at,
                |builder, captures, binders| {
                    let mut lowerer =
                        load_region_lowerer(builder, captures, &environment, &context, at)?;
                    lowerer.load_domain_binders(domain_id, binders, at)?;
                    Ok(lowerer.expression(body)?.leaves)
                },
            )?;
            crate::lower::fold_carry::retain(self.builder);
            self.publish_inactive_assertions(&assertions, at)?;
            return Ok(leaves);
        }
        let environment = std::rc::Rc::new(environment);
        let mut leaves = Vec::with_capacity(body_types.len());
        for (leaf, body_type) in body_types.into_iter().enumerate() {
            let context = self.region_context();
            let environment = std::rc::Rc::clone(&environment);
            let domain = domain.clone();
            leaves.push(self.builder.map(
                domain,
                &captures,
                body_type,
                at,
                move |builder, captures, binders, output| {
                    let mut lowerer =
                        load_region_lowerer(builder, captures, &environment, &context, at)?;
                    lowerer.load_domain_binders(domain_id, binders, at)?;
                    let value = lowerer.expression_leaf(body, leaf, at)?;
                    lowerer.builder.store(output, value, at)
                },
            )?);
        }
        Ok(leaves)
    }

    /// Leaf `leaf` of a value: a record constructor lowers, and coerces to
    /// its declared field type, only the field that holds the leaf.
    fn expression_leaf(
        &mut self,
        expression: dae::ExprId<'dae>,
        leaf: usize,
        at: rumoca_core::Span,
    ) -> Result<solve::ProgramRegister<'program>, solve::SolveProgramConstructionError> {
        let node = self
            .view
            .expression(expression)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        let value = match node.operation() {
            dae::ExpressionOperation::Record(arguments) => {
                let value_type = node.value_type_id();
                let mut selected = None;
                for (ordinal, argument) in arguments.iter().enumerate() {
                    let range = record_field_leaf_range(
                        self.view,
                        value_type,
                        ordinal,
                        self.builder.arithmetic(),
                    )?;
                    selected = selected.or(range.contains(&leaf).then_some((
                        ordinal,
                        argument,
                        range.start,
                    )));
                }
                let (ordinal, argument, start) =
                    selected.ok_or(solve::SolveProgramConstructionError::InvalidCallInterface {
                        provenance: at,
                    })?;
                let (_, field_type) = self.view.record_field(value_type, ordinal).ok_or(
                    solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at },
                )?;
                let field = self.expression(argument)?;
                let value = self.coerce_value(field, field_type, at)?;
                return value.leaves.get(leaf - start).copied().ok_or(
                    solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at },
                );
            }
            _ => self.expression(expression)?,
        };
        value
            .leaves
            .get(leaf)
            .copied()
            .ok_or(solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at })
    }

    fn array_update(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        base: dae::ExprId<'dae>,
        value: dae::ExprId<'dae>,
        subscripts: dae::SubscriptsView<'dae>,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        self.expression(base)?;
        let value = self.expression(value)?;
        self.array_update_with(value_type, base, value, subscripts, at)
    }

    /// Write an already lowered element or slice value into `base`.
    pub(super) fn array_update_with(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        base: dae::ExprId<'dae>,
        value: LoweredValue<'program, 'dae>,
        subscripts: dae::SubscriptsView<'dae>,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let base_value = self.expression(base)?;
        let base_type = self
            .view
            .value_type(base_value.value_type)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        if base_type.is_record() {
            return self.update_record_element(value_type, base_value, value, subscripts, at);
        }
        let mut value_register = value.only_register(at)?;
        let base_scalar = base_type.scalar_type();
        let value_scalar = self
            .view
            .value_type(value.value_type)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
            .scalar_type();
        if base_scalar == dae::ScalarType::Real
            && matches!(
                value_scalar,
                dae::ScalarType::Integer | dae::ScalarType::Enumeration
            )
        {
            value_register = self.builder.convert(
                solve::SolveConversionOperator::IntegerToReal,
                value_register,
                at,
            )?;
        }
        if !base_value.runtime_tensors.is_empty() {
            let base = base_value.only_runtime_tensor(at)?;
            let indices = self.runtime_projection_indices(subscripts, at)?;
            let tensor = self
                .builder
                .runtime_update_element(base, &indices, value_register, at)?;
            return Ok(LoweredValue {
                value_type,
                leaves: Vec::new(),
                runtime_tensors: vec![tensor],
            });
        }
        let base = base_value.only_register(at)?;
        let result = if self.needs_indexed_slice(subscripts) {
            let dimensions = self
                .view
                .value_type(value.value_type)
                .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
                .dimensions()
                .to_vec();
            self.scatter_slice(base, value_register, &dimensions, subscripts, at)?
        } else if self.static_slices(subscripts) {
            let origin = self.contiguous_slice_origin(subscripts, at)?;
            self.builder
                .update_slice(base, value_register, origin, at)?
        } else if subscripts.iter().any(|subscript| {
            matches!(
                subscript,
                dae::SubscriptView::Whole { .. } | dae::SubscriptView::Slice { .. }
            )
        }) {
            let dimensions = self
                .view
                .value_type(value.value_type)
                .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
                .dimensions()
                .to_vec();
            let axes = self.tensor_view_axes(subscripts, &dimensions, at)?;
            self.builder.update_view(base, value_register, &axes, at)?
        } else {
            self.update_indexed(base, base_type.dimensions(), value_register, subscripts, at)?
        };
        Ok(LoweredValue::scalar(value_type, result))
    }

    // SPEC_0021: Exception - exhaustive checked typed-call interface lowering.
    #[allow(clippy::excessive_nesting)]
    fn literal(
        &mut self,
        literal: &dae::DaeLiteral,
        value_type: dae::ValueTypeId<'dae>,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let value = match literal {
            dae::DaeLiteral::Real(value) => {
                solve::SolveValue::real(self.builder.arithmetic(), *value)
            }
            dae::DaeLiteral::Integer(value) | dae::DaeLiteral::Enumeration(value) => {
                solve::SolveValue::integer(self.builder.arithmetic(), *value).map_err(|_| {
                    solve::SolveProgramConstructionError::ProfileMismatch { provenance: at }
                })?
            }
            dae::DaeLiteral::Boolean(value) => solve::SolveValue::boolean(*value),
            dae::DaeLiteral::String(_) => {
                return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                    provenance: at,
                });
            }
        };
        let register = self.builder.constant(value, at)?;
        Ok(LoweredValue::scalar(value_type, register))
    }
}

#[cfg(test)]
mod tests;

impl<'program, 'dae> ExpressionLowerer<'_, 'program, 'dae> {
    fn unary_register(
        &mut self,
        operator: dae::UnaryOperator,
        register: solve::ProgramRegister<'program>,
        at: rumoca_core::Span,
    ) -> Result<solve::ProgramRegister<'program>, solve::SolveProgramConstructionError> {
        match operator {
            dae::UnaryOperator::Plus => Ok(register),
            dae::UnaryOperator::Negate => {
                self.builder
                    .unary(solve::SolveUnaryOperator::Negate, register, at)
            }
            dae::UnaryOperator::Not => {
                self.builder
                    .unary(solve::SolveUnaryOperator::Not, register, at)
            }
        }
    }
}
