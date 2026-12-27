//! Replay the equation and topology owners onto the rebuilt expressions.
//!
//! Owners are rebuilt last because every one of them names expressions and
//! identities the earlier stages produced. The ordering inside is a real
//! dependency chain, not a convention: relations precede the conditions
//! defined against them, conditions precede the roots and discrete owners that
//! activate on them. A holonomic reduction supplies its one residual
//! replacement here, which is the only point where the rebuilt system stops
//! being an exact structural copy of its source.

use rumoca_ir_dae as dae;

use super::declarations::RebuiltDomain;
use super::event_owners::{define_conditions, rebuild_events, rebuild_relations, rebuild_roots};
use super::runtime_quotients::RuntimeQuotientReplayPlan;
use super::temporal::RebuiltClock;
use super::variables::{ReservedVariable, TargetVariable};

pub(super) struct RebuiltOwnerIdentities<'borrow, 'target> {
    pub(super) variables: &'borrow [ReservedVariable<'target>],
    pub(super) domains: &'borrow [RebuiltDomain<'target>],
    pub(super) conditions: &'borrow [dae::ConditionId<'target>],
    pub(super) clocks: &'borrow [RebuiltClock<'target>],
}

pub(super) struct EquationReplacement<'target> {
    pub(super) owner_ordinal: usize,
    pub(super) body_ordinal: Option<usize>,
    pub(super) residual: u32,
    pub(super) replacement: dae::ExprId<'target>,
}

pub(super) fn rebuild_semantic_owners<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::DaeConstruction<'target>,
    expressions: &[dae::ExprId<'target>],
    identities: RebuiltOwnerIdentities<'_, 'target>,
    replacements: &[EquationReplacement<'target>],
    quotients: &mut RuntimeQuotientReplayPlan<'target>,
) -> Result<(), dae::DaeConstructionError> {
    rebuild_equations(
        source,
        target,
        expressions,
        identities.domains,
        replacements,
    )?;
    rebuild_initial_discrete_values(source, target, expressions, identities.variables)?;
    rebuild_initial_parameter_values(source, target, expressions, identities.variables)?;
    let relations = rebuild_relations(source, target, expressions, quotients)?;
    define_conditions(
        source,
        target,
        expressions,
        identities.conditions,
        &relations,
        identities.clocks,
        quotients,
    )?;
    rebuild_discrete_equations(source, target, expressions, identities.conditions)?;
    rebuild_roots(
        source,
        target,
        expressions,
        identities.domains,
        identities.conditions,
        &relations,
        quotients,
    )?;
    quotients.finish(target)?;
    rebuild_events(
        source,
        target,
        expressions,
        identities.variables,
        identities.conditions,
    )?;
    rebuild_discrete_value_owners(
        source,
        target,
        expressions,
        identities.variables,
        identities.conditions,
        identities.domains,
    )?;
    rebuild_model_event_transactions(source, target, expressions, &identities)
}

fn rebuild_model_event_transactions<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::DaeConstruction<'target>,
    expressions: &[dae::ExprId<'target>],
    identities: &RebuiltOwnerIdentities<'_, 'target>,
) -> Result<(), dae::DaeConstructionError> {
    let map_target = |target: dae::ModelEventTarget<'_>| match identities.variables
        [target.variable() as usize]
        .identity
    {
        TargetVariable::DiscreteReal(id) => dae::ModelEventTarget::DiscreteReal(id),
        TargetVariable::DiscreteValue(id) => dae::ModelEventTarget::DiscreteValue(id),
        _ => unreachable!("an event transaction target retains its discrete role"),
    };
    for (_, transaction) in source.model_event_transactions() {
        let targets = transaction.targets().map(map_target);
        let steps = transaction.steps().map(|step| {
            let definitions = step.definitions().map(|definition| {
                dae::ModelEventDefinition::new(
                    map_target(definition.target()),
                    expressions[definition.value().index() as usize],
                    definition.provenance(),
                )
            });
            dae::ModelEventStep::new(
                identities.conditions[step.trigger().index() as usize],
                identities.conditions[step.guard().index() as usize],
                step.clock()
                    .map(|id| identities.clocks[id.index() as usize].clock_id()),
                definitions,
                step.provenance(),
            )
        });
        target
            .model_events(|events| events.transaction(targets, steps, transaction.provenance()))?;
    }
    Ok(())
}

fn rebuild_equations<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::DaeConstruction<'target>,
    expressions: &[dae::ExprId<'target>],
    domains: &[RebuiltDomain<'target>],
    replacements: &[EquationReplacement<'target>],
) -> Result<(), dae::DaeConstructionError> {
    target.continuous(|target| {
        for (owner_ordinal, owner) in source.continuous_owners().enumerate() {
            match owner {
                dae::ContinuousOwnerView::Residual { equation, .. } => {
                    let residual = scalar_equation_replacement(
                        replacements,
                        owner_ordinal,
                        equation.residual().index(),
                    )
                    .map_or(
                        expressions[equation.residual().index() as usize],
                        |replacement| replacement.replacement,
                    );
                    target.component_value_equation(
                        equation.provenance(),
                        residual,
                        equation.occurrence(),
                    )?;
                }
                dae::ContinuousOwnerView::Structured { family, .. } => {
                    rebuild_continuous_family(
                        target,
                        family,
                        expressions,
                        domains,
                        structured_equation_replacement(replacements, owner_ordinal),
                    )?;
                }
            }
        }
        Ok(())
    })?;
    target.initialization(|target| {
        for owner in source.initialization_owners() {
            match owner {
                dae::InitializationOwnerView::Residual { equation, .. } => {
                    target.component_value_equation(
                        equation.provenance(),
                        expressions[equation.residual().index() as usize],
                        equation.occurrence(),
                    )?;
                }
                dae::InitializationOwnerView::Structured { family, .. } => {
                    rebuild_initialization_family(target, family, expressions, domains)?;
                }
            }
        }
        Ok(())
    })
}

fn scalar_equation_replacement<'a, 'target>(
    replacements: &'a [EquationReplacement<'target>],
    owner_ordinal: usize,
    residual: u32,
) -> Option<&'a EquationReplacement<'target>> {
    replacements.iter().find(|candidate| {
        candidate.owner_ordinal == owner_ordinal
            && candidate.body_ordinal.is_none()
            && candidate.residual == residual
    })
}

fn structured_equation_replacement<'a, 'target>(
    replacements: &'a [EquationReplacement<'target>],
    owner_ordinal: usize,
) -> Option<&'a EquationReplacement<'target>> {
    replacements.iter().find(|candidate| {
        candidate.owner_ordinal == owner_ordinal && candidate.body_ordinal.is_some()
    })
}

fn rebuild_initial_parameter_values<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::DaeConstruction<'target>,
    expressions: &[dae::ExprId<'target>],
    variables: &[ReservedVariable<'target>],
) -> Result<(), dae::DaeConstructionError> {
    target.initialization(|target| {
        for definition in source.initial_parameter_values() {
            let value = expressions[definition.value().index() as usize];
            let TargetVariable::Parameter(coordinate) =
                variables[definition.target().index() as usize].identity
            else {
                unreachable!("checked initialization parameter retains its parameter role");
            };
            target.parameter_initial_value(coordinate, value, definition.provenance())?;
        }
        Ok(())
    })
}

/// Replay every MLS §8.6 discrete initial-value definition.
///
/// A structural transform is an exact copy of its source apart from the one
/// residual a reduction replaces, so a definition that survived construction
/// must survive the rebuild. Dropping one here would leave the coordinate at
/// its declared `start` instead of the value the initial algorithm determined —
/// a silently different trajectory rather than a typed failure.
fn rebuild_initial_discrete_values<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::DaeConstruction<'target>,
    expressions: &[dae::ExprId<'target>],
    variables: &[ReservedVariable<'target>],
) -> Result<(), dae::DaeConstructionError> {
    target.initialization(|target| {
        for definition in source.initial_discrete_values() {
            let value = expressions[definition.value().index() as usize];
            let identity = variables[definition.target().index() as usize].identity;
            match identity {
                TargetVariable::DiscreteReal(coordinate) => {
                    target.discrete_real_initial_value(
                        coordinate,
                        value,
                        definition.provenance(),
                    )?;
                }
                TargetVariable::DiscreteValue(coordinate) => {
                    target.discrete_value_initial_value(
                        coordinate,
                        value,
                        definition.provenance(),
                    )?;
                }
                _ => unreachable!(
                    "a checked discrete initial-value target retains its discrete role"
                ),
            }
        }
        Ok(())
    })
}

fn rebuild_discrete_equations<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::DaeConstruction<'target>,
    expressions: &[dae::ExprId<'target>],
    conditions: &[dae::ConditionId<'target>],
) -> Result<(), dae::DaeConstructionError> {
    target.discrete(|target| {
        for index in 0..source.discrete_real_equation_count() {
            let equation = source
                .discrete_real_equation(index)
                .expect("finalized discrete-real equation resolves");
            let residual = expressions[equation.residual().index() as usize];
            let build = |target: &mut dae::ResidualEquation<'_, 'target>| target.residual(residual);
            let dae::DiscreteRealActivation::When { trigger, guard } = equation.activation() else {
                target.real_equation(equation.provenance(), build)?;
                continue;
            };
            let trigger = conditions[trigger.index() as usize];
            let guard = conditions[guard.index() as usize];
            if let Some(lhs) = equation.assignment_target() {
                target.when_real_assignment(
                    trigger,
                    guard,
                    equation.provenance(),
                    expressions[lhs.index() as usize],
                    residual,
                )?;
            } else {
                target.when_real_equation(trigger, guard, equation.provenance(), build)?;
            }
        }
        Ok(())
    })
}

fn rebuild_discrete_value_owners<'target>(
    source: dae::DaeView<'_>,
    target: &mut dae::DaeConstruction<'target>,
    expressions: &[dae::ExprId<'target>],
    variables: &[ReservedVariable<'target>],
    conditions: &[dae::ConditionId<'target>],
    domains: &[RebuiltDomain<'target>],
) -> Result<(), dae::DaeConstructionError> {
    let source_owners = (0..source.discrete_value_owner_count())
        .map(|index| {
            source
                .discrete_value_owner(
                    source
                        .discrete_value_owner_id(index)
                        .expect("finalized B.1c owner ordinal resolves"),
                )
                .expect("finalized B.1c owner identity resolves")
        })
        .collect::<Vec<_>>();
    let rebuilt_targets = source_owners
        .iter()
        .map(|owner| {
            owner
                .targets()
                .iter()
                .map(|source_target| {
                    rebuilt_discrete_value_target(
                        source,
                        target,
                        variables,
                        source_target,
                        owner.provenance(),
                    )
                })
                .collect::<Result<Vec<_>, dae::DaeConstructionError>>()
        })
        .collect::<Result<Vec<_>, dae::DaeConstructionError>>()?;
    let plan = rebuilt_targets.iter().flatten().copied();
    target.b1c_selected(plan, |topology| {
        for (source_owner, targets) in source_owners.into_iter().zip(&rebuilt_targets) {
            let append = |target_owner: &mut dae::DiscreteValueOwner<'_, 'target>| {
                rebuild_discrete_value_branches(target_owner, source_owner, expressions, conditions)
            };
            // STRUCT-T10 reconstruction retains SPEC_0032's issued compact
            // scope and EXPR-012's output-sampling classification. Replaying
            // either through the scalar discrete owner loses that authority.
            match source_owner.structure() {
                Some(structure) => topology.structured_owner(
                    source_owner.provenance(),
                    domains[structure.domain().index() as usize].id,
                    structure.scalar_view(),
                    targets.iter().map(|target| target.variable()),
                    append,
                )?,
                None if source_owner.observed() => topology.observed_owner(
                    source_owner.provenance(),
                    targets.iter().map(|target| target.variable()),
                    append,
                )?,
                None => topology.selected_owner(
                    source_owner.provenance(),
                    targets.iter().copied(),
                    append,
                )?,
            };
        }
        Ok(())
    })
}

fn rebuild_discrete_value_branches<'target>(
    target: &mut dae::DiscreteValueOwner<'_, 'target>,
    source: dae::DiscreteValueOwnerView<'_>,
    expressions: &[dae::ExprId<'target>],
    conditions: &[dae::ConditionId<'target>],
) -> Result<(), dae::DaeConstructionError> {
    for branch in source.branches().iter() {
        let values = branch
            .values()
            .iter()
            .map(|(value, provenance)| (expressions[value.index() as usize], provenance));
        match branch.activation() {
            dae::DiscreteBranchActivation::Always => {
                target.always(branch.provenance(), values)?;
            }
            dae::DiscreteBranchActivation::When { trigger, guard } => {
                target.when(
                    conditions[trigger.index() as usize],
                    conditions[guard.index() as usize],
                    branch.provenance(),
                    values,
                )?;
            }
        }
    }
    Ok(())
}

fn rebuilt_discrete_value_target<'source, 'target>(
    source: dae::DaeView<'source>,
    target: &mut dae::DaeConstruction<'target>,
    variables: &[ReservedVariable<'target>],
    source_target: dae::DiscreteValueTarget<'source>,
    provenance: dae::DaeProvenance,
) -> Result<dae::DiscreteValueTarget<'target>, dae::DaeConstructionError> {
    let TargetVariable::DiscreteValue(variable) =
        variables[source_target.variable().index() as usize].identity
    else {
        unreachable!("checked B.1c owner target retains its discrete-value role")
    };
    match source_target.scalar_selection() {
        Some(_) => {
            let indices = source.discrete_value_target_indices(source_target).ok_or(
                dae::DaeConstructionError::InvalidDiscreteElementSelection {
                    target: source_target.variable().index(),
                    span: provenance.span(),
                },
            )?;
            target.discrete_value_element(variable, &indices, provenance)
        }
        None => Ok(variable.into()),
    }
}

fn rebuild_continuous_family<'target>(
    target: &mut dae::ContinuousEquations<'_, 'target>,
    family: dae::StructuredFamilyView<'_>,
    expressions: &[dae::ExprId<'target>],
    domains: &[RebuiltDomain<'target>],
    replacement: Option<&EquationReplacement<'target>>,
) -> Result<(), dae::DaeConstructionError> {
    let domain = domains[family.domain().index() as usize].id;
    target.structured_family(
        family.provenance(),
        domain,
        family.scalar_view(),
        |target| rebuild_family_bodies(target, family, expressions, replacement),
    )?;
    Ok(())
}

fn rebuild_initialization_family<'target>(
    target: &mut dae::InitializationEquations<'_, 'target>,
    family: dae::StructuredFamilyView<'_>,
    expressions: &[dae::ExprId<'target>],
    domains: &[RebuiltDomain<'target>],
) -> Result<(), dae::DaeConstructionError> {
    let domain = domains[family.domain().index() as usize].id;
    target.structured_family(
        family.provenance(),
        domain,
        family.scalar_view(),
        |target| rebuild_family_bodies(target, family, expressions, None),
    )?;
    Ok(())
}

fn rebuild_family_bodies<'target>(
    target: &mut dae::StructuredResiduals<'_, 'target>,
    family: dae::StructuredFamilyView<'_>,
    expressions: &[dae::ExprId<'target>],
    replacement: Option<&EquationReplacement<'target>>,
) -> Result<(), dae::DaeConstructionError> {
    for (body_ordinal, body) in family.bodies().iter().enumerate() {
        let rebuilt = replacement
            .filter(|replacement| {
                replacement.body_ordinal == Some(body_ordinal)
                    && replacement.residual == body.index()
            })
            .map_or(expressions[body.index() as usize], |replacement| {
                replacement.replacement
            });
        target.body(rebuilt)?;
    }
    Ok(())
}
