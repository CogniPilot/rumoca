//! Acyclic value definitions in evaluation order for construction-time seeds.
//!
//! Elimination keeps a structured family `target[binders] = value` as a
//! residual owner. A seed only evaluates the value, so such a family seeds its
//! whole array beside the whole-coordinate definitions it depends on.

use std::collections::BTreeMap;

use super::families::family_element_definition;
use super::order::elimination_order;
use super::{
    CausalDefinitions, DefinedValue, HashMap, HashSet, dae, expression_dependencies,
    expression_references,
};

pub struct CausalSeed<'dae> {
    target: dae::AlgebraicId<'dae>,
    source: SeedSource<'dae>,
}

enum SeedSource<'dae> {
    Defined(DefinedValue<'dae>),
    Family(dae::ExprId<'dae>, dae::DomainId<'dae>),
}

impl<'dae> CausalSeed<'dae> {
    pub fn target(&self) -> dae::AlgebraicId<'dae> {
        self.target
    }

    /// The whole expression, a complete row-major set of scalar expressions,
    /// or the single expression mapped over the retained family domain.
    pub fn values(&self) -> &[dae::ExprId<'dae>] {
        match &self.source {
            SeedSource::Family(value, _) => std::slice::from_ref(value),
            SeedSource::Defined(value) => value.expressions(),
        }
    }

    pub fn is_whole(&self) -> bool {
        matches!(self.source, SeedSource::Defined(DefinedValue::Whole(_)))
    }

    pub fn domain(&self) -> Option<dae::DomainId<'dae>> {
        match self.source {
            SeedSource::Family(_, domain) => Some(domain),
            _ => None,
        }
    }
}

/// Every seed after the seeds its value reads. A family in a dependency cycle
/// is omitted; whole definitions keep the order of [`CausalDefinitions`].
pub fn causal_seeds<'dae>(view: dae::DaeView<'dae>) -> Vec<CausalSeed<'dae>> {
    let mut definitions = CausalDefinitions::derive(view);
    let families = family_seeds(view, &definitions);
    let mut seeds = definitions
        .order
        .into_iter()
        .map(|target| {
            let value = definitions
                .definitions
                .remove(&target.index())
                .expect("ordered definition");
            CausalSeed {
                target,
                source: SeedSource::Defined(value),
            }
        })
        .chain(families)
        .collect::<Vec<_>>();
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
            let keep = seed.domain().is_none() || emitted.contains(&position);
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
            seed.values()
                .iter()
                .flat_map(|&value| expression_dependencies(view, value).algebraic)
                .filter_map(|dependency| positions.get(&dependency).copied())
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
            source: SeedSource::Family(value, family.domain()),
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
