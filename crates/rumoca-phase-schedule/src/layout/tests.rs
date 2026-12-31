// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::*;
use std::collections::BTreeSet;

const SCALAR: u32 = 0;
const DENSE: u32 = 1;
const SPARSE: u32 = 2;

fn variant(inputs: &[u32], output: u32, duration_ns: u64, conversions: &[(u32, u64)]) -> Variant {
    Variant {
        inputs: inputs.to_vec(),
        output,
        duration_ns,
        conversions: conversions.iter().copied().collect(),
    }
}

// Price a complete assignment from the union of consumer demands. This needs
// neither a live frontier nor any assumptions about when conversions occur.
fn replay(regions: &[Region], choices: &[usize]) -> Option<u64> {
    assert_eq!(choices.len(), regions.len());
    let mut demands = BTreeSet::new();
    let mut total = 0;
    for (region, &choice) in regions.iter().zip(choices) {
        let selected = &region.variants[choice];
        total += selected.duration_ns;
        demands.extend(
            region
                .inputs
                .iter()
                .copied()
                .zip(selected.inputs.iter().copied()),
        );
    }
    for (source, layout) in demands {
        let producer = &regions[source].variants[choices[source]];
        if producer.output != layout {
            total += *producer.conversions.get(&layout)?;
        }
    }
    Some(total)
}

fn exhaustive(regions: &[Region]) -> u64 {
    let assignments: usize = regions.iter().map(|r| r.variants.len()).product();
    let mut choices = vec![0; regions.len()];
    (0..assignments)
        .filter_map(|mut index| {
            for (region, choice) in regions.iter().zip(&mut choices) {
                *choice = index % region.variants.len();
                index /= region.variants.len();
            }
            replay(regions, &choices)
        })
        .min()
        .expect("the scalar assignment is always feasible")
}

fn conversions_for(output: u32, draw: &mut impl FnMut(u32) -> u32) -> Vec<(u32, u64)> {
    let mut conversions = Vec::new();
    for layout in [SCALAR, DENSE, SPARSE] {
        if layout != output && draw(3) != 0 {
            conversions.push((layout, u64::from(draw(9))));
        }
    }
    conversions
}

fn fixture(mut seed: u32) -> Vec<Region> {
    let mut draw = |limit: u32| {
        seed = seed.wrapping_mul(1_664_525).wrapping_add(1_013_904_223);
        (seed >> 8) % limit
    };
    let mut regions = Vec::new();
    for index in 0..6 {
        let inputs: Vec<_> = (0..index).filter(|_| draw(2) == 0).collect();
        let mut variants = Vec::new();
        for option in 0..2 + index % 2 {
            let output = if option == 0 { SCALAR } else { draw(3) };
            let conversions = conversions_for(output, &mut draw);
            let required: Vec<_> = inputs
                .iter()
                .map(|_| if option == 0 { SCALAR } else { draw(3) })
                .collect();
            variants.push(variant(
                &required,
                output,
                1 + u64::from(draw(20)),
                &conversions,
            ));
        }
        regions.push(Region { inputs, variants });
    }
    regions
}

#[test]
fn selected_layouts_match_exhaustive_assignments() {
    for seed in 0..384 {
        let regions = fixture(seed);
        let plan = select(&regions, 1024).unwrap();
        let cost = replay(&regions, &plan.choices);
        assert_eq!(cost, Some(plan.duration_ns), "replay seed {seed}");
        assert_eq!(
            plan.duration_ns,
            exhaustive(&regions),
            "minimum seed {seed}"
        );
    }
}

#[test]
fn a_conversion_pays_off_only_when_shared_by_both_consumers() {
    let consumer = || Region {
        inputs: vec![0],
        variants: vec![
            variant(&[SCALAR], SCALAR, 4, &[]),
            variant(&[DENSE], SCALAR, 1, &[]),
        ],
    };
    let producer = Region {
        inputs: vec![],
        variants: vec![
            variant(&[], SCALAR, 3, &[(DENSE, 4)]),
            variant(&[], DENSE, 8, &[]),
        ],
    };
    let regions = [producer, consumer(), consumer()];
    assert_eq!(select(&regions[..2], 32).unwrap().choices, [0, 0]);
    let plan = select(&regions, 32).unwrap();
    assert_eq!(plan.choices, [0, 1, 1]);
    assert_eq!(plan.duration_ns, 9);
}

#[test]
fn independent_producers_choose_different_layouts_at_a_join() {
    let producer = |scalar, dense| Region {
        inputs: vec![],
        variants: vec![
            variant(&[], SCALAR, scalar, &[]),
            variant(&[], DENSE, dense, &[]),
        ],
    };
    let join = Region {
        inputs: vec![0, 1],
        variants: vec![
            variant(&[DENSE, DENSE], DENSE, 1, &[]),
            variant(&[SCALAR, DENSE], DENSE, 2, &[]),
            variant(&[SCALAR, SCALAR], SCALAR, 1, &[]),
        ],
    };
    let plan = select(&[producer(1, 7), producer(7, 1), join], 32).unwrap();
    assert_eq!(plan.choices, [0, 1, 1]);
    assert_eq!(plan.duration_ns, 4);
}

#[test]
fn chain_forgets_dead_layouts_and_keeps_only_two_live_choices() {
    const N: usize = 1024;
    let mut regions = Vec::new();
    for i in 0..N {
        let inputs: Vec<_> = i.checked_sub(1).into_iter().collect();
        let step = |layout, other, fast| {
            variant(
                &vec![layout; inputs.len()],
                layout,
                if fast { 1 } else { 5 },
                &[(other, 3)],
            )
        };
        let variants = vec![
            step(SCALAR, DENSE, i < N / 2),
            step(DENSE, SCALAR, i >= N / 2),
        ];
        regions.push(Region { inputs, variants });
    }
    let budget = 2 + 4 * (N - 1);
    let plan = select(&regions, budget).unwrap();
    assert_eq!(plan.evaluations, budget);
    assert_eq!(plan.duration_ns, N as u64 + 3);
    assert_eq!(replay(&regions, &plan.choices), Some(plan.duration_ns));
    let bytes = vec![vec![0, 0]; N];
    let analysis = analyze_resident(&regions, &bytes, 0, 2 * budget).unwrap();
    assert_eq!(analysis.evaluations, 2 * budget);
    assert_eq!(analysis.best.plan.selection, plan);
    for (i, row) in bytes.iter().enumerate() {
        for v in 0..row.len() {
            assert!(analysis.conditional(i, v).is_some());
        }
    }
    let witness = analysis.choices_for(N / 2, 0).unwrap();
    assert_eq!(witness[N / 2], 0);
    assert_eq!(
        u128::from(replay(&regions, &witness).unwrap()),
        analysis.conditional(N / 2, 0).unwrap().duration_ns
    );
}

#[test]
fn execution_keeps_one_remote_copy_and_charges_the_return_direction() {
    const HOST: u32 = 7;
    const DEVICE: u32 = 11;
    let regions = [
        Region {
            inputs: vec![],
            variants: vec![variant(&[], HOST, 0, &[(DEVICE, 17)])],
        },
        Region {
            inputs: vec![0],
            variants: vec![
                variant(&[HOST], HOST, 24, &[(DEVICE, 17)]),
                variant(&[DEVICE], DEVICE, 2, &[(HOST, 8)]),
            ],
        },
        Region {
            inputs: vec![0, 1, 0],
            variants: vec![
                variant(&[HOST, HOST, HOST], HOST, 20, &[]),
                variant(&[DEVICE, DEVICE, DEVICE], DEVICE, 3, &[(HOST, 8)]),
            ],
        },
        Region {
            inputs: vec![2, 0],
            variants: vec![variant(&[HOST, HOST], HOST, 1, &[])],
        },
    ];
    let deployment = plan(&regions, 100).unwrap();
    assert_eq!(deployment.selection.duration_ns, 31);
    assert_eq!(deployment.selection.choices, [0, 1, 1, 0]);
    let bytes = [vec![0], vec![0, 0], vec![0, 0], vec![0]];
    let analysis = analyze_resident(&regions, &bytes, 0, 100).unwrap();
    assert_eq!(analysis.conditional(1, 1).unwrap().duration_ns, 31);
    assert_eq!(analysis.conditional(2, 1).unwrap().duration_ns, 31);
    assert_eq!(analysis.choices_for(1, 1).unwrap(), [0, 1, 1, 0]);
    assert_eq!(
        deployment.steps,
        [
            Step::Run {
                region: 0,
                variant: 0,
                duration_ns: 0
            },
            Step::Convert {
                producer: 0,
                source: HOST,
                target: DEVICE,
                duration_ns: 17
            },
            Step::Run {
                region: 1,
                variant: 1,
                duration_ns: 2
            },
            Step::Run {
                region: 2,
                variant: 1,
                duration_ns: 3
            },
            Step::Convert {
                producer: 2,
                source: DEVICE,
                target: HOST,
                duration_ns: 8
            },
            Step::Run {
                region: 3,
                variant: 0,
                duration_ns: 1
            },
        ]
    );
    assert_eq!(plan(&regions, 0), Err(LayoutError::BudgetExceeded));
    let fixed = plan_for(&regions, &[0, 0, 0, 0]).unwrap();
    assert_eq!(fixed.steps.len(), 4);
    assert_eq!(fixed.selection.duration_ns, 45);
    assert_eq!(
        plan_for(&regions, &[0, 0, 0]),
        Err(LayoutError::WrongChoiceCount {
            expected: 4,
            found: 3
        })
    );
    assert_eq!(
        plan_for(&regions, &[0, 2, 0, 0]),
        Err(LayoutError::UnknownVariant {
            region: 1,
            variant: 2
        })
    );
}

fn check_marginals(
    analysis: &ResidentAnalysis,
    regions: &[Region],
    bytes: &[Vec<u64>],
    expected: &[Vec<Option<(u64, u64)>>],
    seed: u32,
) {
    for (r, row) in expected.iter().enumerate() {
        for (v, &cost) in row.iter().enumerate() {
            let expected_cost = cost.map(|(duration_ns, resident_bytes)| ResidentCost {
                duration_ns: duration_ns.into(),
                resident_bytes,
            });
            assert_eq!(
                analysis.conditional(r, v),
                expected_cost,
                "seed {seed}, {r}/{v}"
            );
            let witness = analysis.choices_for(r, v);
            let Some(optimum) = expected_cost else {
                assert!(witness.is_none());
                continue;
            };
            let choices = witness.unwrap();
            assert_eq!(choices[r], v);
            let priced = replay(regions, &choices).unwrap();
            let used: u64 = choices.iter().zip(bytes).map(|(&v, row)| row[v]).sum();
            assert_eq!(u128::from(priced), optimum.duration_ns);
            assert_eq!(used, optimum.resident_bytes);
        }
    }
}

#[test]
fn resident_plans_match_exhaustive_mixed_layouts() {
    for seed in 0..192 {
        let regions = fixture(seed);
        let bytes: Vec<Vec<u64>> = regions
            .iter()
            .enumerate()
            .map(|(i, r)| {
                (0..r.variants.len())
                    .map(|v| ((seed as usize + 3 * i + 7 * v) % 11) as u64)
                    .collect()
            })
            .collect();
        let cap = u64::from(seed % 51);
        let mut expected: Vec<Vec<Option<(u64, u64)>>> =
            bytes.iter().map(|row| vec![None; row.len()]).collect();
        let mut choices = vec![0; regions.len()];
        let assignments: usize = regions.iter().map(|r| r.variants.len()).product();
        let best = (0..assignments)
            .filter_map(|mut index| {
                for (region, choice) in regions.iter().zip(&mut choices) {
                    *choice = index % region.variants.len();
                    index /= region.variants.len();
                }
                let used: u64 = choices.iter().zip(&bytes).map(|(&v, row)| row[v]).sum();
                if used > cap {
                    return None;
                }
                let ns = replay(&regions, &choices)?;
                let cost = (ns, used);
                for (row, &v) in expected.iter_mut().zip(&choices) {
                    row[v] = Some(row[v].map_or(cost, |old| old.min(cost)));
                }
                Some(cost)
            })
            .min();
        let analysis = analyze_resident(&regions, &bytes, cap, 4096);
        let actual = match plan_resident(&regions, &bytes, cap, 2048) {
            Ok(selected) => {
                let analysis = analysis.unwrap();
                assert_eq!(analysis.best, selected, "seed {seed}");
                check_marginals(&analysis, &regions, &bytes, &expected, seed);
                let p = selected.plan.selection;
                assert_eq!(Some(p.duration_ns), replay(&regions, &p.choices));
                Some((p.duration_ns, selected.resident_bytes))
            }
            Err(error @ LayoutError::Infeasible { .. }) => {
                assert_eq!(analysis, Err(error));
                None
            }
            Err(e) => panic!("unexpected error {e}"),
        };
        assert_eq!(actual, best, "seed {seed}");
    }
}

fn independent(times: &[u64]) -> Region {
    Region {
        inputs: vec![],
        variants: times.iter().map(|&t| variant(&[], DENSE, t, &[])).collect(),
    }
}

#[test]
fn reverse_budget_counts_additional_suffix_prices_and_dominated_choices() {
    let regions = [independent(&[0, 0]), independent(&[4, 1])];
    let bytes = [vec![0, 1], vec![1, 4]];
    let result = analyze_resident(&regions, &bytes, 4, 9).unwrap();
    assert_eq!(result.best.plan.selection.evaluations, 4);
    assert_eq!(result.evaluations, 9);
    assert_eq!(result.best.plan.selection.choices, [0, 1]);
    assert_eq!(result.choices_for(0, 1).unwrap(), [1, 0]);
    assert_eq!(result.conditional(0, 1).unwrap().resident_bytes, 2);
    assert_eq!(result.conditional(0, 1).unwrap().duration_ns, 4);
    assert_eq!(result.choices_for(1, 0).unwrap(), [0, 0]);
    for budget in [0, 3, 4, 8] {
        assert_eq!(
            analyze_resident(&regions, &bytes, 4, budget),
            Err(LayoutError::BudgetExceeded)
        );
    }
}

#[test]
fn forced_costs_preserve_ties_and_large_times_without_wrapping_bytes() {
    let mut regions = [independent(&[0, u64::MAX, 0]), independent(&[1, 1, 1])];
    let bytes = [vec![0, 0, u64::MAX], vec![3, 1, 1]];
    let result = analyze_resident(&regions, &bytes, u64::MAX, 32).unwrap();
    assert_eq!(result.best.plan.selection.choices, [0, 1]);
    assert_eq!(result.choices_for(0, 1).unwrap(), [1, 1]);
    assert_eq!(result.choices_for(1, 2).unwrap(), [0, 2]);
    assert_eq!(result.conditional(1, 1), result.conditional(1, 2));
    assert_eq!(
        result.conditional(0, 1),
        Some(ResidentCost {
            duration_ns: u128::from(u64::MAX) + 1,
            resident_bytes: 1
        })
    );
    for (region, variant) in [(0, 2), (0, usize::MAX), (usize::MAX, 0)] {
        assert_eq!(result.conditional(region, variant), None);
        assert_eq!(result.choices_for(region, variant), None);
    }
    regions[0].variants[0].duration_ns = u64::MAX;
    assert_eq!(
        analyze_resident(&regions, &bytes, u64::MAX, 32),
        Err(LayoutError::TimeOverflow)
    );
    let empty = analyze_resident(&[], &[], 0, 0).unwrap();
    assert_eq!(empty.evaluations, 0);
    assert!(empty.choices_for(0, 0).is_none());
}

#[test]
fn invalid_conversions_prune_only_their_own_branches() {
    let regions = [
        Region {
            inputs: vec![],
            variants: vec![variant(&[], SCALAR, 1, &[]), variant(&[], DENSE, 2, &[])],
        },
        Region {
            inputs: vec![0],
            variants: vec![
                variant(&[SPARSE], SCALAR, 1, &[]),
                variant(&[DENSE], SCALAR, 2, &[]),
            ],
        },
    ];
    let bytes = [vec![0, 0], vec![0, 0]];
    let result = analyze_resident(&regions, &bytes, 0, 12).unwrap();
    assert_eq!(result.evaluations, 12);
    assert_eq!(result.conditional(0, 0), None);
    assert_eq!(result.conditional(1, 0), None);
    assert_eq!(result.choices_for(1, 1).unwrap(), [1, 1]);
    assert!(matches!(
        analyze_resident(&regions, &[vec![0, 0], vec![]], 0, 0),
        Err(LayoutError::WrongAllocationCount { region: 1, .. })
    ));
}

#[test]
fn later_allocations_can_need_a_slower_prefix_after_its_last_use() {
    let regions = [independent(&[1, 2, 5, 5]), independent(&[8, 1])];
    let bytes = [vec![6, 4, 3, 2], vec![1, 5]];
    let best = plan_resident(&regions, &bytes, 7, 10).unwrap();
    assert_eq!(best.plan.selection.choices, [3, 1]);
    assert_eq!(best.plan.selection.duration_ns, 6);
    assert_eq!(best.resident_bytes, 7);
    assert_eq!(best.plan.selection.evaluations, 10);
    assert_eq!(
        plan_resident(&regions, &bytes, 7, 9),
        Err(LayoutError::BudgetExceeded)
    );
    assert_eq!(
        plan_resident(&regions, &[vec![u64::MAX; 4], vec![1; 2]], u64::MAX, 8),
        Err(LayoutError::Infeasible { region: 1 })
    );
    assert!(matches!(
        plan_resident(&regions, &[vec![], vec![]], 7, 0),
        Err(LayoutError::WrongAllocationCount { region: 0, .. })
    ));
    assert!(matches!(
        plan_resident(&regions, &[], 7, 0),
        Err(LayoutError::WrongChoiceCount { .. })
    ));
    assert_eq!(plan_resident(&[], &[], 0, 0).unwrap().resident_bytes, 0);
}
