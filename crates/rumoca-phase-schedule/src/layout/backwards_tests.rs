// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{LayoutError, Plan, Region, Step, Variant, plan_backwards, plan_for};

fn variant(inputs: &[u32], output: u32, ns: u64, copies: &[(u32, u64)]) -> Variant {
    Variant {
        inputs: inputs.to_vec(),
        output,
        duration_ns: ns,
        conversions: copies.iter().copied().collect(),
    }
}

// Enumerate the entire Cartesian product independently of either search.
// Only the forward replay of a fixed assignment supplies costs and steps.
fn exhaustive(regions: &[Region]) -> Option<Plan> {
    let count: usize = regions.iter().map(|r| r.variants.len()).product();
    let mut choices = vec![0; regions.len()];
    (0..count)
        .filter_map(|mut index| {
            for (choice, region) in choices.iter_mut().zip(regions) {
                *choice = index % region.variants.len();
                index /= region.variants.len();
            }
            match plan_for(regions, &choices) {
                Ok(plan) => Some(plan),
                Err(LayoutError::Infeasible { .. }) => None,
                Err(error) => panic!("unexpected replay error for {choices:?}: {error}"),
            }
        })
        .min_by(|a, b| {
            let (a, b) = (&a.selection, &b.selection);
            (a.duration_ns, &a.choices).cmp(&(b.duration_ns, &b.choices))
        })
}

fn check(regions: &[Region]) {
    let actual = plan_backwards(regions, 4096);
    let Some(expected) = exhaustive(regions) else {
        assert!(
            matches!(actual, Err(LayoutError::Infeasible { .. })),
            "{regions:?} yielded {actual:?}"
        );
        return;
    };
    let mut actual = actual.unwrap_or_else(|e| panic!("{regions:?} failed with {e}"));
    // Replay performs no search. Compare the entire materialized deployment.
    actual.selection.evaluations = 0;
    assert_eq!(actual, expected, "{regions:?}");
}

fn candidate(index: u32, arity: usize, v: u32, transfers: u32, pattern: u32) -> Variant {
    let output = (v + pattern) % 2;
    let required: Vec<_> = (0..arity).map(|k| (v + pattern * k as u32) % 2).collect();
    let cost = (v + index * pattern) % 3;
    let copy = (1 - output, u64::from((v + pattern) % 3));
    let allowed = transfers & (1 << (2 * index + output)) != 0;
    variant(
        &required,
        output,
        cost.into(),
        allowed.then_some(copy).as_slice(),
    )
}

fn dag(mut edges: u32, transfers: u32, pattern: u32) -> Vec<Region> {
    (0..4)
        .map(|i| {
            let mut inputs = Vec::new();
            for j in 0..i {
                if edges & 1 != 0 {
                    inputs.push(j);
                }
                edges >>= 1;
            }
            if pattern == 2
                && let Some(&first) = inputs.first()
            {
                inputs.push(first);
            }
            let variants = (0..2 + u32::from(i == 1))
                .map(|v| candidate(i as u32, inputs.len(), v, transfers, pattern))
                .collect();
            Region { inputs, variants }
        })
        .collect()
}

#[test]
fn every_four_region_dag_matches_exhaustive_forward_replay() {
    // Six possible edges in topological order. Each of the first three
    // producers may offer neither, either or both transfer directions.
    for edges in 0..64 {
        for transfers in 0..64 {
            for pattern in 0..3 {
                check(&dag(edges, transfers, pattern));
            }
        }
    }
}

#[test]
fn fanout_shares_each_copy_across_repeated_operands_and_consumers() {
    let mut regions = [
        Region {
            inputs: vec![],
            variants: vec![
                variant(&[], 7, 2, &[(11, 5), (19, 9)]),
                variant(&[], 11, 17, &[(7, 3), (19, 2)]),
            ],
        },
        Region {
            inputs: vec![0, 0, 0],
            variants: vec![variant(&[11, 11, 7], 7, 2, &[(11, 4)])],
        },
        Region {
            inputs: vec![0, 1, 0, 0],
            variants: vec![variant(&[19, 11, 11, 19], 7, 1, &[])],
        },
    ];
    check(&regions);
    let plan = plan_backwards(&regions, 64).unwrap();
    assert_eq!(plan.selection.duration_ns, 23);
    let copies: Vec<_> = plan
        .steps
        .iter()
        .filter_map(|step| match step {
            Step::Convert {
                producer, target, ..
            } => Some((*producer, *target)),
            Step::Run { .. } => None,
        })
        .collect();
    assert_eq!(copies, [(0, 11), (0, 19), (1, 11)]);

    // The same output layout can still have variant-specific transfer
    // costs. Only after truncation are both the producer and its rates fixed.
    regions[0].variants[1] = variant(&[], 7, 4, &[(11, 2), (19, 1)]);
    check(&regions);
    regions[0].variants.truncate(1);
    check(&regions);
}

#[test]
fn separate_variants_cannot_jointly_supply_an_unreachable_transfer() {
    let mut regions = [
        Region {
            inputs: vec![],
            variants: vec![variant(&[], 7, 1, &[]), variant(&[], 11, 2, &[])],
        },
        Region {
            inputs: vec![0, 0],
            variants: vec![variant(&[7, 11], 7, 1, &[])],
        },
    ];
    assert!(exhaustive(&regions).is_none());
    check(&regions);
    regions[0].variants[1].conversions.insert(7, 5);
    check(&regions);
    assert_eq!(
        plan_backwards(&regions, 64).unwrap().selection.choices,
        [1, 0]
    );
}

#[test]
fn equal_cost_suffixes_use_caller_order_when_their_demands_merge() {
    let regions = [
        Region {
            inputs: vec![],
            variants: vec![variant(&[], 7, 1, &[])],
        },
        Region {
            inputs: vec![0],
            variants: vec![variant(&[7], 11, 3, &[]), variant(&[7], 7, 1, &[])],
        },
        Region {
            inputs: vec![1],
            variants: vec![variant(&[7], 7, 3, &[]), variant(&[11], 7, 1, &[])],
        },
    ];
    check(&regions);
    let plan = plan_backwards(&regions, 64).unwrap();
    assert_eq!(plan.selection.choices, [0, 0, 1]);
    let budget = plan.selection.evaluations;
    assert_eq!(plan_backwards(&regions, budget), Ok(plan));
    assert_eq!(
        plan_backwards(&regions, budget - 1),
        Err(LayoutError::BudgetExceeded)
    );
}

#[test]
fn pinned_inputs_of_a_connected_chain_fit_linear_work() {
    const N: usize = 74;
    let source = Region {
        inputs: vec![],
        variants: vec![variant(&[], 0, 0, &[(1, 2)])],
    };
    let mut regions = vec![source; N];
    // Each consumer needs one distinct pinned source and, after the first,
    // its predecessor. Delaying all remote charges to the source regions
    // would keep a distinct suffix for every subset of remote inputs.
    for i in 0..N {
        let mut inputs = vec![i];
        if i > 0 {
            inputs.push(N + i - 1);
        }
        let local = vec![0; inputs.len()];
        let mut remote = local.clone();
        remote[0] = 1;
        regions.push(Region {
            inputs,
            variants: vec![variant(&local, 0, 1, &[]), variant(&remote, 0, 0, &[])],
        });
    }
    let plan = plan_backwards(&regions, 3 * N).unwrap();
    assert_eq!(plan.selection.choices, [0; 2 * N]);
    assert_eq!(plan.selection.duration_ns, N as u64);
    assert_eq!(plan.steps.len(), 2 * N);
}

#[test]
fn only_the_minimum_must_fit_in_a_duration() {
    assert_eq!(plan_backwards(&[], 0), plan_for(&[], &[]));
    let mut regions = [
        Region {
            inputs: vec![],
            variants: vec![variant(&[], 7, u64::MAX, &[])],
        },
        Region {
            inputs: vec![0],
            variants: vec![variant(&[7], 7, 1, &[])],
        },
    ];
    assert_eq!(plan_backwards(&regions, 64), Err(LayoutError::TimeOverflow));
    regions[1].variants.push(variant(&[7], 7, 0, &[]));
    let plan = plan_backwards(&regions, 64).unwrap();
    assert_eq!(plan.selection.choices, [0, 1]);
    assert_eq!(plan.selection.duration_ns, u64::MAX);
}
