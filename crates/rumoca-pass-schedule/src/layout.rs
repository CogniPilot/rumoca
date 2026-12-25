// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Exact layout selection for a fixed topological order on one serial resource.
//!
//! The caller supplies proven, interchangeable implementations and prices.
//! A conversion is made directly from the producer's output on first use.
//! Its result remains available to every later consumer of that value. The
//! caller must allow enough storage for those live copies. Distinct regions
//! can use the same layout number without sharing a value.
//!
//! At each cut, two prefixes with the same live producers, implementations
//! and materialized copies have identical future choices. Keep the cheaper
//! prefix. Work can grow exponentially with the number of live alternatives,
//! so a failed budget returns no recommendation. Keep the original deployment
//! in that case. Concurrent resources require a separate schedule evaluation.

#[cfg(test)]
mod tests;

use std::{
    collections::{BTreeMap, BTreeSet},
    fmt,
};

#[derive(Clone, Debug)]
pub struct Region {
    /// Earlier region indices in operand order.
    pub inputs: Vec<usize>,
    pub variants: Vec<Variant>,
}

#[derive(Clone, Debug)]
pub struct Variant {
    /// Required input layouts, one per operand.
    pub inputs: Vec<u32>,
    pub output: u32,
    /// Local execution time, excluding conversions of inputs.
    pub duration_ns: u64,
    /// Additional layouts this output can directly supply and their costs.
    pub conversions: BTreeMap<u32, u64>,
}

#[derive(Debug, PartialEq, Eq)]
pub struct Selection {
    /// Indices into each region's variants, in caller order.
    pub choices: Vec<usize>,
    pub duration_ns: u64,
    /// Transitions considered, including infeasible alternatives.
    pub evaluations: usize,
}

#[derive(Debug, PartialEq, Eq)]
pub enum LayoutError {
    InvalidInput { region: usize, input: usize },
    WrongArity { region: usize, variant: usize },
    Infeasible { region: usize },
    BudgetExceeded,
    TimeOverflow,
}

impl fmt::Display for LayoutError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::InvalidInput { region, input } => {
                write!(f, "region {region} must follow its input {input}")
            }
            Self::WrongArity { region, variant } => {
                write!(
                    f,
                    "region {region} variant {variant} has the wrong input count"
                )
            }
            Self::Infeasible { region } => write!(f, "no legal layout at region {region}"),
            Self::BudgetExceeded => f.write_str("layout search exhausted its transition budget"),
            Self::TimeOverflow => f.write_str("minimum layout time exceeds u64 nanoseconds"),
        }
    }
}

impl std::error::Error for LayoutError {}

fn last_uses(regions: &[Region]) -> Result<Vec<usize>, LayoutError> {
    let mut last: Vec<_> = (0..regions.len()).collect();
    for (region, task) in regions.iter().enumerate() {
        for &input in &task.inputs {
            if input >= region {
                return Err(LayoutError::InvalidInput { region, input });
            }
            last[input] = region;
        }
        for (variant, implementation) in task.variants.iter().enumerate() {
            if implementation.inputs.len() != task.inputs.len() {
                return Err(LayoutError::WrongArity { region, variant });
            }
        }
    }
    Ok(last)
}

#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
struct Live {
    variant: usize,
    copies: BTreeSet<u32>,
}

type Frontier = BTreeMap<usize, Live>;

fn extend(
    regions: &[Region],
    last: &[usize],
    frontier: &Frontier,
    region: usize,
    variant: usize,
) -> Option<(Frontier, u128)> {
    let task = &regions[region];
    let implementation = &task.variants[variant];
    let mut cost = u128::from(implementation.duration_ns);
    let mut next = frontier.clone();
    for (&input, &required) in task.inputs.iter().zip(&implementation.inputs) {
        let value = next.get_mut(&input).expect("earlier operand is live");
        let source = &regions[input].variants[value.variant];
        if required != source.output && value.copies.insert(required) {
            cost += u128::from(*source.conversions.get(&required)?);
        }
    }
    next.retain(|&input, _| last[input] > region);
    if last[region] > region {
        next.insert(
            region,
            Live {
                variant,
                copies: BTreeSet::new(),
            },
        );
    }
    Some((next, cost))
}

#[derive(Clone, Copy, Default)]
struct Prefix {
    // Saturating here cannot hide a representable solution. Costs never decrease.
    ns: u128,
    parent: Option<usize>,
}

/// Return the minimum supplied serial cost, or fail without a partial plan.
/// Ties retain the first transition in deterministic frontier and variant order.
pub fn select(regions: &[Region], budget: usize) -> Result<Selection, LayoutError> {
    let last = last_uses(regions)?;
    let mut current = BTreeMap::from([(Frontier::new(), Prefix::default())]);
    let mut trace = Vec::new();
    let mut evaluations = 0;
    for (region, task) in regions.iter().enumerate() {
        let mut next = BTreeMap::<Frontier, Prefix>::new();
        let transitions = current.iter().flat_map(|(frontier, prefix)| {
            (0..task.variants.len()).map(move |variant| (frontier, prefix, variant))
        });
        for (frontier, prefix, variant) in transitions {
            if evaluations == budget {
                return Err(LayoutError::BudgetExceeded);
            }
            evaluations += 1;
            let Some((state, cost)) = extend(regions, &last, frontier, region, variant) else {
                continue;
            };
            let ns = prefix.ns.saturating_add(cost);
            if next.get(&state).is_some_and(|prev| prev.ns <= ns) {
                continue;
            }
            let parent = Some(trace.len());
            trace.push((variant, prefix.parent));
            next.insert(state, Prefix { ns, parent });
        }
        if next.is_empty() {
            return Err(LayoutError::Infeasible { region });
        }
        current = next;
    }
    let winner = current[&Frontier::new()];
    let mut choices = Vec::with_capacity(regions.len());
    let mut link = winner.parent;
    while let Some(i) = link {
        let (variant, parent) = trace[i];
        choices.push(variant);
        link = parent;
    }
    choices.reverse();
    Ok(Selection {
        choices,
        duration_ns: winner
            .ns
            .try_into()
            .map_err(|_| LayoutError::TimeOverflow)?,
        evaluations,
    })
}

#[cfg(test)]
mod validation {
    use super::*;

    fn constant(ns: u64) -> Region {
        let implementation = Variant {
            inputs: vec![],
            output: 0,
            duration_ns: ns,
            conversions: BTreeMap::new(),
        };
        Region {
            inputs: vec![],
            variants: vec![implementation; 2],
        }
    }

    #[test]
    fn budget_counts_ties_and_checks_overflow_only_on_the_winner() {
        assert!(select(&[], 0).unwrap().choices.is_empty());
        let mut tasks = [constant(u64::MAX), constant(1)];
        assert_eq!(select(&tasks, 3), Err(LayoutError::BudgetExceeded));
        assert_eq!(select(&tasks, 4), Err(LayoutError::TimeOverflow));
        tasks[1].variants[1].duration_ns = 0;
        let selected = select(&tasks, 4).unwrap();
        assert_eq!(selected.duration_ns, u64::MAX);
        assert_eq!(selected.choices, [0, 1]);
    }

    #[test]
    fn malformed_or_unreachable_layout_fails_closed() {
        let mut tasks = [constant(0), constant(1)];
        tasks[1].inputs.push(1);
        assert_eq!(
            select(&tasks, 6),
            Err(LayoutError::InvalidInput {
                region: 1,
                input: 1
            })
        );
        tasks[1].inputs[0] = 0;
        assert_eq!(
            select(&tasks, 6),
            Err(LayoutError::WrongArity {
                region: 1,
                variant: 0
            })
        );
        for v in &mut tasks[1].variants {
            v.inputs.push(1);
        }
        assert_eq!(
            select(&tasks, 6),
            Err(LayoutError::Infeasible { region: 1 })
        );
    }
}
