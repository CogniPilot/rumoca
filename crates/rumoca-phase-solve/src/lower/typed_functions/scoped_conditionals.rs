mod assigned;
mod selection;

use assigned::AssignedRegionInputs;
pub(super) use assigned::{StateKey, bind_states};
use std::collections::BTreeSet;

use super::assertions::{BranchStatements, ConditionalStatements, statement_roots};
use super::captures::BranchEnvironment;
use super::*;

#[derive(Clone)]
struct ScopedConditionalPlan<'dae> {
    owner: dae::FunctionConditionalId<'dae>,
    conditions: Vec<dae::ExprId<'dae>>,
    source: ConditionalStatements<'dae>,
    outputs: Vec<dae::FunctionDefinitionView<'dae>>,
    pending: Vec<usize>,
    provenance: rumoca_core::Span,
}

struct ScopedResults<'program> {
    values: Vec<solve::ProgramRegister<'program>>,
    states: Vec<solve::ProgramAssignedState<'program>>,
}

impl<'program, 'dae> ExpressionLowerer<'_, 'program, 'dae> {
    pub(super) fn scoped_conditional(
        &mut self,
        conditional: dae::FunctionConditionalBodyView<'dae>,
    ) -> Result<(), solve::SolveProgramConstructionError> {
        let provenance = conditional.declaration().span();
        let source = self
            .conditional_statements
            .get(&conditional.id())
            .cloned()
            .ok_or(solve::SolveProgramConstructionError::InvalidRegion { provenance })?;
        if self.next_direct_assertion != source.assertions.start {
            return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
        }
        let mut plan = ScopedConditionalPlan {
            owner: conditional.id(),
            conditions: conditional.conditions().collect(),
            outputs: conditional.outputs().collect(),
            source,
            pending: Vec::new(),
            provenance,
        };
        if self.guard_is_implied(&plan) {
            let results = self.scoped_branch_values(&plan, &plan.source.branches[0])?;
            return self.publish_scoped(&plan, results);
        }
        if self.is_total_selection(&plan) {
            return self.scoped_selection(&plan);
        }
        // The first guard belongs to this source point; later guards stay in
        // the corresponding false regions.
        if let Some(condition) = plan.conditions.first() {
            self.expression(*condition)?;
        }
        let requirements = self.scoped_branch_requirements(&plan, 0)?;
        self.capture_environment_for_branches(&requirements)?;
        let mut pending = self
            .unissued_assertion_slots(
                requirements
                    .iter()
                    .flat_map(|branch| branch.expressions.iter().copied()),
            )
            .into_iter()
            .collect::<BTreeSet<_>>();
        for index in plan.source.assertions.clone() {
            let declaration = &self.direct_assertions[index];
            pending.insert(declaration.predicate_output - self.assertion_output_base);
            pending.extend(
                declaration
                    .message_values
                    .iter()
                    .map(|(_, output)| output - self.assertion_output_base),
            );
        }
        plan.pending = pending.into_iter().collect();
        let results = self.scoped_conditional_chain(&plan, 0)?;
        self.publish_scoped(&plan, results)
    }

    /// Whether the conditional is one guarded branch with nothing else whose
    /// guard consists of tests the early-exit predicate of the enclosing fold
    /// names: that branch runs on every pass.
    fn guard_is_implied(&self, plan: &ScopedConditionalPlan<'dae>) -> bool {
        let [guard] = plan.conditions.as_slice() else {
            return false;
        };
        plan.source.branches.len() == 1
            && plan.source.fallback.branch.statements().next().is_none()
            && plan.source.assertions.is_empty()
            && plan.source.branches[0].assertions.is_empty()
            && !self.implied_guards.is_empty()
            && super::implied_guards::implied(self.view, &self.implied_guards, *guard)
    }

    /// Record the values and assigned states one lowered conditional defines.
    fn publish_scoped(
        &mut self,
        plan: &ScopedConditionalPlan<'dae>,
        results: ScopedResults<'program>,
    ) -> Result<(), solve::SolveProgramConstructionError> {
        let provenance = plan.provenance;
        let destinations = results.values;
        let mut state_offset = 0;
        for value in &plan.source.states {
            let value_type = function_value_type(self.view, *value, provenance)?;
            let count =
                lower_value_type_leaves(self.view, value_type, self.builder.arithmetic())?.len();
            let end = state_offset + count;
            let states = results
                .states
                .get(state_offset..end)
                .ok_or(solve::SolveProgramConstructionError::InvalidProjection { provenance })?
                .to_vec();
            self.assigned_values.insert((plan.owner, *value), states);
            state_offset = end;
        }
        if state_offset != results.states.len() {
            return Err(solve::SolveProgramConstructionError::InvalidProjection { provenance });
        }
        let mut offset = 0usize;
        for definition in &plan.outputs {
            let value_type = function_value_type(self.view, definition.target(), provenance)?;
            let count =
                lower_value_type_leaves(self.view, value_type, self.builder.arithmetic())?.len();
            let end = offset
                .checked_add(count)
                .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance })?;
            let leaves = destinations
                .get(offset..end)
                .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance })?
                .to_vec();
            self.function_values
                .insert(definition.id(), LoweredValue::fixed(value_type, leaves));
            offset = end;
        }
        if destinations.len() != offset + plan.pending.len() {
            return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
        }
        for slot in plan.pending.iter().copied() {
            let value = self.inactive_slot(slot, provenance)?;
            if self.predicate_values[slot].replace(value).is_some() {
                return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
            }
        }
        self.next_direct_assertion = plan.source.assertions.end;
        Ok(())
    }

    fn scoped_branch_requirements(
        &self,
        plan: &ScopedConditionalPlan<'dae>,
        first: usize,
    ) -> Result<Vec<BranchEnvironment<'dae>>, solve::SolveProgramConstructionError> {
        plan.source.branches[first..]
            .iter()
            .chain(std::iter::once(&plan.source.fallback))
            .map(|source| {
                let scope = source.branch.body_scope();
                let mut expressions =
                    statement_roots(source.branch.statements(), &|owner, value| {
                        self.assigned_values.contains_key(&(owner, value))
                    });
                let mut enclosing_outputs = Vec::new();
                // This guard was evaluated in the parent. Only later guards
                // belong to the false continuation; arm reads remain roots.
                expressions.extend(plan.conditions.iter().skip(first + 1).copied());
                for index in source.assertions.clone() {
                    expressions.extend(
                        self.direct_assertions[index]
                            .message_values
                            .iter()
                            .map(|(value, _)| *value),
                    );
                }
                for definition in &plan.outputs {
                    let outgoing = self.scoped_branch_definition(
                        source,
                        definition.target(),
                        plan.provenance,
                    )?;
                    // A branch can publish a definition already evaluated by
                    // its enclosing scope. Capture that value by definition
                    // identity, including when its RHS is a call.
                    match scope.relation(outgoing.id()) {
                        Some(dae::FunctionScopeRelation::Enclosing) => {
                            enclosing_outputs.push(outgoing)
                        }
                        Some(dae::FunctionScopeRelation::Region) => {
                            expressions.push(outgoing.rhs())
                        }
                        _ => {
                            return Err(solve::SolveProgramConstructionError::InvalidRegion {
                                provenance: outgoing.provenance().span(),
                            });
                        }
                    }
                }
                Ok(BranchEnvironment {
                    expressions,
                    enclosing_outputs,
                    scope,
                })
            })
            .collect()
    }

    fn scoped_branch_definition(
        &self,
        source: &BranchStatements<'dae>,
        target: dae::FunctionValueId<'dae>,
        provenance: rumoca_core::Span,
    ) -> Result<dae::FunctionDefinitionView<'dae>, solve::SolveProgramConstructionError> {
        let Some(dae::FunctionAssignedState::Assigned(definition)) = source.branch.outgoing(target)
        else {
            return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
        };
        self.view
            .function_definition(definition)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)
    }

    fn scoped_conditional_chain(
        &mut self,
        plan: &ScopedConditionalPlan<'dae>,
        first: usize,
    ) -> Result<ScopedResults<'program>, solve::SolveProgramConstructionError> {
        let Some(condition) = plan.conditions.get(first) else {
            return self.scoped_branch_values(plan, &plan.source.fallback);
        };
        let condition = self
            .expression(*condition)?
            .only_register(plan.provenance)?;
        let output_types = self.scoped_output_types(plan)?;
        let requirements = self.scoped_branch_requirements(plan, first)?;
        let (captures, environment) = self.capture_environment_for_branches(&requirements)?;
        let context = self.region_context();
        let true_environment = environment.clone();
        let true_context = context.clone();
        let true_plan = plan.clone();
        let false_plan = plan.clone();
        let state_environment = self.assigned_capture_environment();
        if !plan.source.states.is_empty() || !state_environment.keys.is_empty() {
            return self.scoped_assigned_chain(
                plan,
                first,
                condition,
                AssignedRegionInputs {
                    captures: &captures,
                    output_types,
                    environment,
                    context,
                    state_environment,
                },
            );
        }
        // Every later condition is the guard of one `elseif` arm, evaluated
        // only when every earlier test failed; it reads the captures and
        // returns them unchanged.
        let provenance = plan.provenance;
        let arms = (first + 1..plan.conditions.len())
            .map(|branch| {
                let condition = plan.conditions[branch];
                let (guard_environment, guard_context) = (environment.clone(), context.clone());
                let (body_environment, body_context) = (environment.clone(), context.clone());
                let body_plan = plan.clone();
                self.builder.conditional_arm(
                    &captures,
                    // The guard only decides: it rebinds no capture.
                    &[],
                    output_types.clone(),
                    provenance,
                    move |builder, inputs, outputs| {
                        let mut lowerer = load_region_lowerer(
                            builder,
                            inputs,
                            &guard_environment,
                            &guard_context,
                            provenance,
                        )?;
                        let taken = lowerer.expression(condition)?.only_register(provenance)?;
                        outputs.decide(lowerer.builder, taken, provenance)
                    },
                    move |builder, inputs, outputs| {
                        let mut lowerer = load_region_lowerer(
                            builder,
                            inputs,
                            &body_environment,
                            &body_context,
                            provenance,
                        )?;
                        lowerer.store_scoped_branch(
                            &body_plan,
                            &body_plan.source.branches[branch],
                            outputs,
                        )
                    },
                )
            })
            .collect::<Result<Vec<_>, _>>()?;
        let values = self.builder.conditional_chain(
            condition,
            &captures,
            (arms, output_types),
            plan.provenance,
            move |builder, inputs, outputs| {
                let mut lowerer = load_region_lowerer(
                    builder,
                    inputs,
                    &true_environment,
                    &true_context,
                    true_plan.provenance,
                )?;
                lowerer.store_scoped_branch(&true_plan, &true_plan.source.branches[first], outputs)
            },
            move |builder, inputs, outputs| {
                let mut lowerer = load_region_lowerer(
                    builder,
                    inputs,
                    &environment,
                    &context,
                    false_plan.provenance,
                )?;
                lowerer.store_scoped_branch(&false_plan, &false_plan.source.fallback, outputs)
            },
        )?;
        Ok(ScopedResults {
            values,
            states: Vec::new(),
        })
    }

    fn scoped_output_types(
        &self,
        plan: &ScopedConditionalPlan<'dae>,
    ) -> Result<Vec<solve::SolveValueType>, solve::SolveProgramConstructionError> {
        let mut output_types = Vec::new();
        for definition in &plan.outputs {
            let ty = function_value_type(self.view, definition.target(), plan.provenance)?;
            output_types.extend(lower_value_type_leaves(
                self.view,
                ty,
                self.builder.arithmetic(),
            )?);
        }
        output_types.extend(self.pending_slot_types(&plan.pending));
        Ok(output_types)
    }

    fn store_scoped_branch(
        &mut self,
        plan: &ScopedConditionalPlan<'dae>,
        source: &BranchStatements<'dae>,
        outputs: &[solve::ProgramSlot<'program>],
    ) -> Result<(), solve::SolveProgramConstructionError> {
        let values = self.scoped_branch_values(plan, source)?;
        store_scoped_results(self, outputs, values.values, plan.provenance)
    }

    fn scoped_branch_values(
        &mut self,
        plan: &ScopedConditionalPlan<'dae>,
        source: &BranchStatements<'dae>,
    ) -> Result<ScopedResults<'program>, solve::SolveProgramConstructionError> {
        self.next_direct_assertion = source.assertions.start;
        self.statements(source.branch.statements())?;
        if self.next_direct_assertion != source.assertions.end {
            return Err(solve::SolveProgramConstructionError::InvalidCallOutput {
                provenance: plan.provenance,
            });
        }
        let mut values = Vec::new();
        for output in &plan.outputs {
            let definition =
                self.scoped_branch_definition(source, output.target(), plan.provenance)?;
            values.extend(self.function_definition_value(definition)?.leaves);
        }
        for slot in &plan.pending {
            values.push(self.inactive_slot(*slot, plan.provenance)?);
        }
        let mut states = Vec::new();
        for value in &plan.source.states {
            states.extend(self.assigned_branch_value(source.branch, *value, plan.provenance)?);
        }
        Ok(ScopedResults { values, states })
    }
}

fn store_scoped_results<'program, 'dae>(
    lowerer: &mut ExpressionLowerer<'_, 'program, 'dae>,
    outputs: &[solve::ProgramSlot<'program>],
    values: Vec<solve::ProgramRegister<'program>>,
    provenance: rumoca_core::Span,
) -> Result<(), solve::SolveProgramConstructionError> {
    if outputs.len() != values.len() {
        return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
    }
    for (output, value) in outputs.iter().zip(values) {
        lowerer.builder.store(*output, value, provenance)?;
    }
    Ok(())
}
