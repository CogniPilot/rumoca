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
//! prefix, or the nondominated time and storage tradeoffs when allocations
//! must fit a capacity. Work can grow exponentially with the number of live alternatives,
//! so a failed budget returns no recommendation. Keep the original deployment
//! in that case. Concurrent resources require a separate schedule evaluation.

mod backwards;
#[cfg(test)]
mod backwards_tests;
mod marginal;
#[cfg(test)]
mod tests;

pub use backwards::plan_backwards;
pub use marginal::{ResidentAnalysis, ResidentCost, analyze_resident};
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
    InvalidInput {
        region: usize,
        input: usize,
    },
    WrongArity {
        region: usize,
        variant: usize,
    },
    WrongChoiceCount {
        expected: usize,
        found: usize,
    },
    WrongOutputCount {
        expected: usize,
        found: usize,
    },
    WrongAllocationCount {
        region: usize,
        expected: usize,
        found: usize,
    },
    UnknownVariant {
        region: usize,
        variant: usize,
    },
    Infeasible {
        region: usize,
    },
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
            Self::WrongChoiceCount { expected, found } => {
                write!(f, "expected {expected} region choices, found {found}")
            }
            Self::WrongOutputCount { expected, found } => {
                write!(f, "expected {expected} result destinations, found {found}")
            }
            Self::WrongAllocationCount {
                region,
                expected,
                found,
            } => {
                write!(
                    f,
                    "expected {expected} allocation prices at region {region}, found {found}"
                )
            }
            Self::UnknownVariant { region, variant } => {
                write!(f, "unknown variant {variant} for region {region}")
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
    mut convert: impl FnMut(Step),
) -> Option<(Frontier, u128)> {
    let task = &regions[region];
    let implementation = &task.variants[variant];
    let mut cost = u128::from(implementation.duration_ns);
    let mut next = frontier.clone();
    for (&input, &required) in task.inputs.iter().zip(&implementation.inputs) {
        let value = next.get_mut(&input).expect("earlier operand is live");
        let source = &regions[input].variants[value.variant];
        if required != source.output && value.copies.insert(required) {
            let duration_ns = *source.conversions.get(&required)?;
            cost += u128::from(duration_ns);
            convert(Step::Convert {
                producer: input,
                source: source.output,
                target: required,
                duration_ns,
            });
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
struct Point {
    // Saturating here cannot hide a representable solution. Costs never decrease.
    ns: u128,
    parent: Option<usize>,
}

type Curve = BTreeMap<u64, Point>;
type Cut = BTreeMap<Frontier, Curve>;
type Trace = Vec<(usize, Option<usize>)>;

fn boundary() -> Cut {
    Cut::from([(Frontier::new(), Curve::from([(0, Point::default())]))])
}

fn follow(trace: &Trace, mut link: Option<usize>, choices: &mut Vec<usize>) {
    while let Some(i) = link {
        let (variant, parent) = trace[i];
        choices.push(variant);
        link = parent;
    }
}

/// Serial execution with a capacity for allocations that survive the whole pass.
/// Reserve temporary workspace, including live conversion copies, separately.
#[derive(Debug, PartialEq, Eq)]
pub struct ResidentPlan {
    pub plan: Plan,
    pub resident_bytes: u64,
}

/// Minimize time, breaking ties by resident storage. Each row of `bytes` prices
/// the persistent allocations of one region's variants in declaration order.
/// Unlike live values these allocations survive the region's final consumer
/// (for example a forward tape needed in a subsequent reverse traversal).
pub fn plan_resident(
    regions: &[Region],
    bytes: &[Vec<u64>],
    capacity: u64,
    budget: usize,
) -> Result<ResidentPlan, LayoutError> {
    validate_bytes(regions, bytes)?;
    let Forward {
        selection,
        resident_bytes,
        ..
    } = search(regions, capacity, budget, |r, v| bytes[r][v], drop)?;
    Ok(ResidentPlan {
        plan: materialize(regions, selection)?,
        resident_bytes,
    })
}

fn validate_bytes(regions: &[Region], bytes: &[Vec<u64>]) -> Result<(), LayoutError> {
    if bytes.len() != regions.len() {
        return Err(LayoutError::WrongChoiceCount {
            expected: regions.len(),
            found: bytes.len(),
        });
    }
    for (region, (r, row)) in regions.iter().zip(bytes).enumerate() {
        if row.len() != r.variants.len() {
            return Err(LayoutError::WrongAllocationCount {
                region,
                expected: r.variants.len(),
                found: row.len(),
            });
        }
    }
    Ok(())
}

// Costs strictly decrease with storage on each live frontier. Only the
// immediate predecessor needs to be checked for dominance.
// Discard the consecutive larger allocations that the new point dominates.
fn admit(
    curve: &mut Curve,
    bytes: u64,
    ns: u128,
    variant: usize,
    link: Option<usize>,
    trace: &mut Trace,
) {
    if curve
        .range(..=bytes)
        .next_back()
        .is_some_and(|(_, p)| p.ns <= ns)
    {
        return;
    }
    while let Some((&key, p)) = curve.range(bytes..).next() {
        if p.ns < ns {
            break;
        }
        curve.remove(&key);
    }
    let parent = Some(trace.len());
    trace.push((variant, link));
    curve.insert(bytes, Point { ns, parent });
}

/// Return the minimum supplied serial cost, or fail without a partial plan.
/// Ties retain the first transition in deterministic frontier and variant order.
pub fn select(regions: &[Region], budget: usize) -> Result<Selection, LayoutError> {
    Ok(search(regions, 0, budget, |_, _| 0, drop)?.selection)
}

struct Forward {
    selection: Selection,
    resident_bytes: u64,
    trace: Trace,
    last: Vec<usize>,
}

fn charge(evaluations: &mut usize, budget: usize) -> Result<(), LayoutError> {
    if *evaluations >= budget {
        return Err(LayoutError::BudgetExceeded);
    }
    *evaluations += 1;
    Ok(())
}

fn search(
    regions: &[Region],
    capacity: u64,
    budget: usize,
    bytes: impl Fn(usize, usize) -> u64,
    mut save: impl FnMut(Cut),
) -> Result<Forward, LayoutError> {
    let last = last_uses(regions)?;
    let mut current = boundary();
    let mut trace = Vec::new();
    let mut evaluations = 0;
    for (region, task) in regions.iter().enumerate() {
        let mut next = Cut::new();
        let transitions = current.iter().flat_map(|(frontier, curve)| {
            curve.iter().flat_map(move |(&used, prefix)| {
                (0..task.variants.len()).map(move |variant| (frontier, used, prefix, variant))
            })
        });
        for (frontier, used, prefix, variant) in transitions {
            charge(&mut evaluations, budget)?;
            let allocation = bytes(region, variant);
            if allocation > capacity - used {
                continue;
            }
            let Some((state, cost)) = extend(regions, &last, frontier, region, variant, |_| {})
            else {
                continue;
            };
            let ns = prefix.ns.saturating_add(cost);
            let allocated = used + allocation;
            let curve = next.entry(state).or_default();
            admit(curve, allocated, ns, variant, prefix.parent, &mut trace);
        }
        if next.is_empty() {
            return Err(LayoutError::Infeasible { region });
        }
        save(current);
        current = next;
    }
    let (&resident_bytes, winner) = current[&Frontier::new()]
        .last_key_value()
        .expect("a feasible, nonempty cost curve");
    let mut choices = Vec::with_capacity(regions.len());
    follow(&trace, winner.parent, &mut choices);
    choices.reverse();
    let selection = Selection {
        choices,
        duration_ns: winner
            .ns
            .try_into()
            .map_err(|_| LayoutError::TimeOverflow)?,
        evaluations,
    };
    Ok(Forward {
        selection,
        resident_bytes,
        trace,
        last,
    })
}

/// One operation of a selected serial deployment. A layout can encode both
/// where a value resides and how its entries are represented there.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Step {
    /// Produce a new copy without invalidating the original. Several consumers
    /// can share it. A transfer is a conversion between memory domains.
    Convert {
        producer: usize,
        source: u32,
        target: u32,
        duration_ns: u64,
    },
    Run {
        region: usize,
        variant: usize,
        duration_ns: u64,
    },
}

#[derive(Debug, PartialEq, Eq)]
pub struct Plan {
    pub selection: Selection,
    pub steps: Vec<Step>,
}

/// Materialize precisely the conversions charged in the selected deployment.
/// The search stores only predecessor links. Replay its winning transitions
/// once so the consumer never needs to infer which buffers to copy.
pub fn plan(regions: &[Region], budget: usize) -> Result<Plan, LayoutError> {
    materialize(regions, select(regions, budget)?)
}

fn materialize(regions: &[Region], selection: Selection) -> Result<Plan, LayoutError> {
    let mut plan = plan_for(regions, &selection.choices)?;
    debug_assert_eq!(selection.duration_ns, plan.selection.duration_ns);
    plan.selection.evaluations = selection.evaluations;
    Ok(plan)
}

/// Price and materialize an explicit assignment under the same rules as the
/// optimizer. Useful for replaying a deployment or comparing a reference.
pub fn plan_for(regions: &[Region], choices: &[usize]) -> Result<Plan, LayoutError> {
    if choices.len() != regions.len() {
        return Err(LayoutError::WrongChoiceCount {
            expected: regions.len(),
            found: choices.len(),
        });
    }
    let last = last_uses(regions)?;
    let mut frontier = Frontier::new();
    let mut steps = Vec::with_capacity(regions.len());
    let mut duration_ns = 0u64;
    for (region, &variant) in choices.iter().enumerate() {
        let selected = regions[region]
            .variants
            .get(variant)
            .ok_or(LayoutError::UnknownVariant { region, variant })?;
        let (next, cost) = extend(regions, &last, &frontier, region, variant, |copy| {
            steps.push(copy)
        })
        .ok_or(LayoutError::Infeasible { region })?;
        duration_ns = (u128::from(duration_ns) + cost)
            .try_into()
            .map_err(|_| LayoutError::TimeOverflow)?;
        frontier = next;
        steps.push(Step::Run {
            region,
            variant,
            duration_ns: selected.duration_ns,
        });
    }
    let selection = Selection {
        choices: choices.to_vec(),
        duration_ns,
        evaluations: 0,
    };
    Ok(Plan { selection, steps })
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
