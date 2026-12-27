//! Acyclic value definitions in evaluation order for construction-time seeds.
//!
//! Elimination keeps a structured family `target[binders] = value` as a
//! residual owner. A seed only evaluates the value, so such a family seeds its
//! whole array beside the whole-coordinate definitions it depends on.

use std::collections::BTreeMap;

use super::families::family_element_definition;
use super::order::elimination_order;
use super::{
    CausalDefinitions, HashMap, HashSet, dae, expression_dependencies, expression_references,
};

pub struct CausalSeed<'dae> {
    pub target: dae::AlgebraicId<'dae>,
    pub value: dae::ExprId<'dae>,
    /// The family domain whose every point `value` is evaluated at, in the
    /// row-major element order of `target`; absent for a whole definition.
    pub domain: Option<dae::DomainId<'dae>>,
}

/// Every seed after the seeds its value reads. A family in a dependency cycle
/// is omitted; whole definitions keep the order of [`CausalDefinitions`].
pub fn causal_seeds<'dae>(view: dae::DaeView<'dae>) -> Vec<CausalSeed<'dae>> {
    let definitions = CausalDefinitions::derive(view);
    let mut seeds = definitions
        .order()
        .iter()
        // One seed evaluates one whole expression. Component definitions
        // participate in dependency ordering without fabricating an array.
        .filter_map(|&target| {
            Some(CausalSeed {
                target,
                value: definitions.definition(target)?,
                domain: None,
            })
        })
        .collect::<Vec<_>>();
    seeds.extend(family_seeds(view, &definitions));
    loop {
        let order = seed_order(view, &seeds);
        if order.len() == seeds.len() {
            let mut slots = seeds.into_iter().map(Some).collect::<Vec<_>>();
            return order
                .into_iter()
                .map(|position| slots[position].take().expect("each seed is ordered once"))
                .collect();
        }
        let emitted = order.into_iter().collect::<HashSet<_>>();
        let mut position = 0;
        seeds.retain(|seed| {
            let keep = seed.domain.is_none() || emitted.contains(&position);
            position += 1;
            keep
        });
    }
}

fn seed_order<'dae>(view: dae::DaeView<'dae>, seeds: &[CausalSeed<'dae>]) -> Vec<usize> {
    let positions = seeds
        .iter()
        .enumerate()
        .map(|(position, seed)| (seed.target.index(), position))
        .collect::<HashMap<_, _>>();
    let prerequisites = seeds
        .iter()
        .map(|seed| {
            expression_dependencies(view, seed.value)
                .algebraic
                .iter()
                .filter_map(|dependency| positions.get(dependency).copied())
                .collect::<Vec<_>>()
        })
        .collect::<Vec<_>>();
    elimination_order(&prerequisites)
}

fn family_seeds<'dae>(
    view: dae::DaeView<'dae>,
    definitions: &CausalDefinitions<'dae>,
) -> Vec<CausalSeed<'dae>> {
    let mut seeds = BTreeMap::<u32, Option<CausalSeed<'dae>>>::new();
    for owner in view.continuous_owners() {
        let dae::ContinuousOwnerView::Structured { family, .. } = owner else {
            continue;
        };
        let Some((target, value)) = family_element_definition(view, family) else {
            continue;
        };
        let variable = dae::VariableId::from(target);
        let seed = (definitions.definition(target).is_none()
            && !definitions.fully_defines_variable(variable)
            && !expression_references(view, value, target)
            && element_compatible(view, variable, value))
        .then_some(CausalSeed {
            target,
            value,
            domain: Some(family.domain()),
        });
        seeds
            .entry(target.index())
            .and_modify(|ambiguous| *ambiguous = None)
            .or_insert(seed);
    }
    seeds.into_values().flatten().collect()
}

fn element_compatible<'dae>(
    view: dae::DaeView<'dae>,
    variable: dae::VariableId<'dae>,
    value: dae::ExprId<'dae>,
) -> bool {
    view.variable(variable)
        .zip(view.expression(value))
        .is_some_and(|(variable, value)| {
            value.value_type().is_scalar()
                && variable.value_type().scalar_type() == value.value_type().scalar_type()
        })
}
