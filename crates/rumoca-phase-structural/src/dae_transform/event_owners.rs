//! Rebuild checked condition, root, time-event, and event-action owners.
//!
//! These owners form one activation boundary: relations are rebuilt first,
//! reserved conditions are defined against them, roots consume those defined
//! conditions, and event actions retain their typed trigger and branch guard.

use rumoca_ir_dae as dae;

use super::declarations::RebuiltDomain;
use super::expressions::RebuiltIdentities;
use super::runtime_quotients::RuntimeQuotientReplayPlan;
use super::variables::TargetVariable;

/// A condition can stand for a guarded comparison in another copy of
/// the same model arm only if it observes that exact relation. A compound
/// activation would also depend on the other terms of the condition.
pub(super) fn guarded_relation_conditions(
    view: dae::DaeView<'_>,
) -> std::collections::BTreeMap<u32, u32> {
    let mut conditions = std::collections::BTreeMap::new();
    for (_, root) in view.roots() {
        let relation = view
            .relation(root.relation())
            .expect("checked root relation");
        let expression = relation.expression();
        if view.model_arm_of(expression).is_none() {
            continue;
        }
        let condition = view
            .condition(root.activation())
            .expect("checked root activation");
        if let dae::ConditionOperation::Relation(id) = condition.operation()
            && id == root.relation()
        {
            conditions
                .entry(expression.index())
                .or_insert(root.activation().index());
        }
    }
    conditions
}

pub(super) fn rebuild_relations<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::DaeConstruction<'target>,
    expressions: &[dae::ExprId<'target>],
    quotients: &mut RuntimeQuotientReplayPlan<'target>,
) -> Result<Vec<dae::RelationId<'target>>, dae::DaeConstructionError> {
    let mut relations = Vec::with_capacity(source.relation_count());
    for index in 0..source.relation_count() {
        let rebuilt = if let Some(owner) = quotients.relation_owner(index) {
            quotients.replay_relation(owner, target)?
        } else {
            let id = source
                .relation_id(index)
                .expect("finalized relation ordinal resolves");
            let relation = source
                .relation(id)
                .expect("finalized relation identity resolves");
            target.conditions(|conditions| {
                conditions.relation(
                    expressions[relation.expression().index() as usize],
                    relation.provenance(),
                )
            })?
        };
        if rebuilt.index() as usize != index {
            return Err(dae::DaeConstructionError::IncompleteDefinition {
                kind: "rebuilt relation stream",
                index: index as u32,
                span: source
                    .relation(
                        source
                            .relation_id(index)
                            .expect("relation ordinal resolves"),
                    )
                    .expect("relation identity resolves")
                    .provenance()
                    .span(),
            });
        }
        relations.push(rebuilt);
    }
    Ok(relations)
}

pub(super) fn define_conditions<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::DaeConstruction<'target>,
    expressions: &[dae::ExprId<'target>],
    conditions: &[dae::ConditionId<'target>],
    relations: &[dae::RelationId<'target>],
    clocks: &[super::temporal::RebuiltClock<'target>],
    quotients: &mut RuntimeQuotientReplayPlan<'target>,
) -> Result<(), dae::DaeConstructionError> {
    for (index, target_id) in conditions.iter().copied().enumerate() {
        let source_id = source
            .condition_id(index)
            .expect("finalized condition ordinal resolves");
        let condition = source
            .condition(source_id)
            .expect("finalized condition identity resolves");
        if let Some(owner) = quotients.condition_owner(index) {
            quotients.replay_activation(owner, target_id, target)?;
            continue;
        }
        let input = match condition.operation() {
            dae::ConditionOperation::Initial => dae::ConditionInput::Initial,
            dae::ConditionOperation::Always => dae::ConditionInput::Always,
            dae::ConditionOperation::Relation(id) => {
                dae::ConditionInput::Relation(relations[id.index() as usize])
            }
            dae::ConditionOperation::Discrete(expression) => {
                dae::ConditionInput::Discrete(expressions[expression.index() as usize])
            }
            dae::ConditionOperation::Not(id) => {
                dae::ConditionInput::Not(conditions[id.index() as usize])
            }
            dae::ConditionOperation::And(lhs, rhs) => dae::ConditionInput::And(
                conditions[lhs.index() as usize],
                conditions[rhs.index() as usize],
            ),
            dae::ConditionOperation::Or(lhs, rhs) => dae::ConditionInput::Or(
                conditions[lhs.index() as usize],
                conditions[rhs.index() as usize],
            ),
            dae::ConditionOperation::AnyRise(lhs, rhs) => dae::ConditionInput::AnyRise(
                conditions[lhs.index() as usize],
                conditions[rhs.index() as usize],
            ),
            dae::ConditionOperation::Clock(id) => {
                dae::ConditionInput::Clock(clocks[id.index() as usize].clock_id())
            }
        };
        target
            .conditions(|conditions| conditions.define(target_id, input, condition.provenance()))?;
    }
    Ok(())
}

pub(super) fn rebuild_roots<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::DaeConstruction<'target>,
    expressions: &[dae::ExprId<'target>],
    domains: &[RebuiltDomain<'target>],
    conditions: &[dae::ConditionId<'target>],
    relations: &[dae::RelationId<'target>],
    quotients: &mut RuntimeQuotientReplayPlan<'target>,
) -> Result<(), dae::DaeConstructionError> {
    for index in 0..source.root_count() {
        let id = source
            .root_id(index)
            .expect("finalized root ordinal resolves");
        let root = source.root(id).expect("finalized root identity resolves");
        let rebuilt = if let Some(owner) = quotients.root_owner(index) {
            quotients.replay_root(owner, target)?
        } else {
            target.conditions(|target| {
                target.root(
                    relations[root.relation().index() as usize],
                    conditions[root.activation().index() as usize],
                    root.provenance(),
                )
            })?
        };
        if rebuilt.index() as usize != index {
            return Err(dae::DaeConstructionError::IncompleteDefinition {
                kind: "rebuilt root stream",
                index: index as u32,
                span: root.provenance().span(),
            });
        }
    }
    for index in 0..source.structured_root_count() {
        let id = source
            .structured_root_id(index)
            .expect("finalized structured-root ordinal resolves");
        let root = source
            .structured_root(id)
            .expect("finalized structured-root identity resolves");
        let rebuilt = if let Some(owner) = quotients.structured_root_owner(index) {
            quotients.replay_structured_root(owner, domains, target)?
        } else {
            target.conditions(|target| {
                target.structured_root(
                    domains[root.domain().index() as usize].id,
                    expressions[root.expression().index() as usize],
                    root.provenance(),
                )
            })?
        };
        if rebuilt.index() as usize != index {
            return Err(dae::DaeConstructionError::IncompleteDefinition {
                kind: "rebuilt structured root stream",
                index: index as u32,
                span: root.provenance().span(),
            });
        }
    }
    Ok(())
}

pub(super) fn rebuild_events<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::DaeConstruction<'target>,
    expressions: &[dae::ExprId<'target>],
    identities: RebuiltIdentities<'_, 'target>,
) -> Result<(), dae::DaeConstructionError> {
    for index in 0..source.time_event_count() {
        let id = source
            .time_event_id(index)
            .expect("finalized time-event ordinal resolves");
        let event = source
            .time_event(id)
            .expect("finalized time-event identity resolves");
        target.events(|events| match event.operation() {
            dae::TimeEventOperation::Static(instant) => {
                events.time_event(*instant, event.provenance())
            }
            dae::TimeEventOperation::Dynamic(deadline) => events
                .dynamic_time_event(expressions[deadline.index() as usize], event.provenance()),
        })?;
    }
    for index in 0..source.event_action_count() {
        rebuild_event_action(source, target, expressions, identities, index)?;
    }
    Ok(())
}

fn rebuild_event_action<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::DaeConstruction<'target>,
    expressions: &[dae::ExprId<'target>],
    identities: RebuiltIdentities<'_, 'target>,
    index: usize,
) -> Result<(), dae::DaeConstructionError> {
    let id = source
        .event_action_id(index)
        .expect("finalized event-action ordinal resolves");
    let action = source
        .event_action(id)
        .expect("finalized event-action identity resolves");
    let trigger = identities.base.conditions[action.trigger().index() as usize];
    let guard = identities.base.conditions[action.guard().index() as usize];
    target.events(|events| match action.operation() {
        dae::EventActionOperation::Assert { message } => events.assert(
            trigger,
            guard,
            expressions[message.index() as usize],
            action.provenance(),
        ),
        dae::EventActionOperation::Warning { message, condition } => events.warning(
            trigger,
            guard,
            expressions[condition.index() as usize],
            expressions[message.index() as usize],
            action.provenance(),
        ),
        dae::EventActionOperation::Terminate { message } => events.terminate(
            trigger,
            guard,
            expressions[message.index() as usize],
            action.provenance(),
        ),
        dae::EventActionOperation::Print { message } => events.print(
            trigger,
            guard,
            expressions[message.index() as usize],
            action.provenance(),
        ),
        dae::EventActionOperation::Invoke { call } => events.invoke(
            trigger,
            guard,
            expressions[call.index() as usize],
            action.provenance(),
        ),
        dae::EventActionOperation::Procedure {
            function,
            arguments,
        } => {
            let function = identities.functions[function.index() as usize].id;
            let arguments = arguments
                .iter()
                .map(|argument| expressions[argument.index() as usize])
                .collect::<Vec<_>>();
            events.procedure(trigger, guard, function, &arguments, action.provenance())
        }
        dae::EventActionOperation::Reinitialize { state, value } => {
            let TargetVariable::State(state) =
                identities.base.variables[state.index() as usize].identity
            else {
                return Err(dae::DaeConstructionError::IncompleteDefinition {
                    kind: "state mapping for event reinitialization",
                    index: state.index(),
                    span: action.provenance().span(),
                });
            };
            events.reinitialize(
                trigger,
                guard,
                state,
                expressions[value.index() as usize],
                action.provenance(),
            )
        }
    })?;
    Ok(())
}
