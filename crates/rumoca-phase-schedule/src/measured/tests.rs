// SPDX-License-Identifier: Apache-2.0
use super::*;
use crate::embedded::{Footprint, Limits};
use crate::layout::{Region, Variant};

const LIMITS: Limits = Limits {
    flash: 160,
    scratch: 48,
    stack: 20,
    ram: 116,
};

fn variant(inputs: &[u32], output: u32, duration_ns: u64, copies: &[(u32, u64)]) -> Variant {
    Variant {
        inputs: inputs.to_vec(),
        output,
        duration_ns,
        conversions: copies.iter().copied().collect(),
    }
}

// Two readers, one with a repeated operand. The second reader also needs
// the first reader's result in a different layout from the shared input.
fn graph() -> [Region; 3] {
    [
        Region {
            inputs: vec![],
            variants: vec![variant(&[], 0, 4, &[(1, 3)]), variant(&[], 1, 8, &[(0, 6)])],
        },
        Region {
            inputs: vec![0, 0],
            variants: vec![variant(&[0, 0], 2, 5, &[]), variant(&[1, 1], 2, 1, &[])],
        },
        Region {
            inputs: vec![0, 1],
            variants: vec![variant(&[0, 2], 2, 5, &[]), variant(&[1, 2], 2, 1, &[])],
        },
    ]
}

fn linked(choices: [usize; 3]) -> Linked {
    let (flash, scratch, stack) = match choices {
        [0, 0, 0] => (120, 24, 16),
        [1, 1, 1] => (160, 24, 20),
        _ => (130, 48, 16),
    };
    Linked {
        choices: choices.to_vec(),
        footprint: Footprint {
            flash,
            scratch,
            nonstack_ram: 52 + scratch,
            stack_bound: Some(stack),
        },
    }
}

fn inventory() -> Vec<Linked> {
    (0..8)
        .map(|i| linked([i >> 2, (i >> 1) & 1, i & 1]))
        .collect()
}

// Independent complete-assignment oracle. Union demands globally instead
// of maintaining the search's live frontier or calling its replay routine.
fn cost(regions: &[Region], row: &Linked, limits: Limits) -> Option<u128> {
    let f = row.footprint;
    let stack = f.stack_bound?;
    if f.flash > limits.flash
        || f.scratch > limits.scratch
        || stack > limits.stack
        || u128::from(f.nonstack_ram) + u128::from(stack) > u128::from(limits.ram)
    {
        return None;
    }
    let selected = |i: usize| &regions[i].variants[row.choices[i]];
    let mut demands = BTreeSet::new();
    let mut ns = 0u128;
    for (i, node) in regions.iter().enumerate() {
        let v = selected(i);
        ns += u128::from(v.duration_ns);
        demands.extend(node.inputs.iter().copied().zip(v.inputs.iter().copied()));
    }
    for (producer, target) in demands {
        let v = selected(producer);
        if v.output != target {
            ns += u128::from(*v.conversions.get(&target)?);
        }
    }
    Some(ns)
}

fn check_oracle(regions: &[Region], candidates: &[Linked], limits: Limits, complete: bool) {
    let expected = candidates
        .iter()
        .filter_map(|r| cost(regions, r, limits))
        .min();
    let actual = choose(regions, 128, limits, candidates);
    let Some(ns) = expected else {
        assert!(actual.unwrap_err().contains("no feasible"));
        return;
    };
    let decision = actual.unwrap();
    let chosen = candidates
        .iter()
        .find(|r| r.choices == decision.choices)
        .unwrap();
    assert_eq!(cost(regions, chosen, limits), Some(ns));
    assert_eq!(u128::from(decision.duration_ns), ns);
    assert_eq!(decision.complete, complete);
}

#[test]
fn full_and_partial_linked_inventories_match_independent_exhaustive_prices() {
    let mut regions = graph();
    let rows = inventory();
    for copy_ns in [1, 3, 4, 7] {
        regions[0].variants[0].conversions.insert(1, copy_ns);
        for ram in [91, 92, 95, 96, 115, 116] {
            let limits = Limits { ram, ..LIMITS };
            for candidates in [&rows[..], &rows[..3], &rows[1..], &rows[3..4]] {
                check_oracle(&regions, candidates, limits, candidates.len() == rows.len());
            }
        }
    }
    for caps in [
        Limits {
            flash: 119,
            ..LIMITS
        },
        Limits {
            scratch: 23,
            ..LIMITS
        },
        Limits {
            stack: 15,
            ..LIMITS
        },
        Limits {
            scratch: 24,
            stack: 19,
            ..LIMITS
        },
    ] {
        check_oracle(&regions, &rows, caps, true);
    }
}

#[test]
fn ties_preserve_the_frontier_winner_in_either_evidence_order() {
    let mut regions = graph();
    regions[0].variants = vec![variant(&[], 0, 1, &[]), variant(&[], 1, 1, &[])];
    regions[1].variants = vec![variant(&[1, 1], 2, 1, &[]), variant(&[0, 0], 2, 1, &[])];
    regions[2].inputs = vec![1];
    regions[2].variants = vec![variant(&[2], 2, 1, &[])];
    // Only the middle producer is still live at the last cut, so the
    // transition using its first variant wins despite the first choice.
    let mut rows = [linked([0, 1, 0]), linked([1, 0, 0])];
    for _ in 0..2 {
        let decision = choose(&regions, 128, LIMITS, &rows).unwrap();
        assert_eq!(decision.choices, [1, 0, 0]);
        assert!(!decision.complete);
        rows.reverse();
    }
}

#[test]
fn shared_conversion_and_shared_layout_have_different_costs() {
    let mut regions = graph();
    let rows = inventory();
    let best = choose(&regions, 128, LIMITS, &rows).unwrap();
    assert_eq!(best.choices, [0, 1, 1]);
    assert_eq!(best.duration_ns, 9); // 4 + one shared 3 + 1 + 1
    let capped = choose(&regions, 128, Limits { ram: 96, ..LIMITS }, &rows).unwrap();
    assert_eq!(capped.unconstrained_ns, 9);
    assert_eq!(capped.duration_ns, 10);
    assert_eq!(capped.choices, [1, 1, 1]);
    for variant in &mut regions[0].variants {
        variant.output = 0;
        variant.conversions.clear();
    }
    regions[1].variants[1].inputs = vec![0, 0];
    regions[2].variants[1].inputs = vec![0, 2];
    let direct = choose(&regions, 128, LIMITS, &rows).unwrap();
    assert_eq!(direct.choices, [0, 1, 1]);
    assert_eq!(direct.duration_ns, 6);
}

#[test]
fn even_unselected_invalid_assignments_block_a_decision() {
    let mut regions = graph();
    let valid = linked([1, 1, 1]);
    for bad in [vec![1, 1, 1], vec![0, 1], vec![0, 2, 0]] {
        let mut row = valid.clone();
        row.choices = bad;
        assert!(choose(&regions, 128, LIMITS, &[valid.clone(), row]).is_err());
    }
    let f = valid.footprint;
    for footprint in [
        Footprint {
            stack_bound: None,
            ..f
        },
        Footprint { flash: 0, ..f },
        Footprint {
            nonstack_ram: 0,
            ..f
        },
        Footprint {
            nonstack_ram: u64::MAX,
            ..f
        },
    ] {
        let mut row = linked([0, 0, 0]);
        row.footprint = footprint;
        assert!(choose(&regions, 128, LIMITS, &[valid.clone(), row]).is_err());
    }
    regions[0].variants[0].conversions.clear();
    assert!(choose(&regions, 128, LIMITS, &inventory()).is_err());
    let only = choose(&regions, 128, LIMITS, &[valid]).unwrap();
    assert_eq!(only.duration_ns, 10);
    assert!(!only.complete);
}

#[test]
fn budget_charges_every_transition_and_every_linked_replay() {
    let regions = graph();
    let rows = inventory();
    let replays = rows.len() * regions.len();
    // Two producer choices, four first-reader transitions and eight
    // second-reader transitions across the four live copy states.
    let budget = 2 + 4 + 8 + replays;
    assert_eq!(
        choose(&regions, budget, LIMITS, &rows).unwrap().evaluations,
        budget
    );
    for short in [0, replays - 1, replays, budget - 1] {
        assert!(
            choose(&regions, short, LIMITS, &rows)
                .unwrap_err()
                .contains("budget")
        );
    }
}

#[test]
fn malformed_or_overflowing_prices_never_win_by_wrapping() {
    assert!(measured_ns(&[]).is_err());
    assert!(measured_ns(&[2, 0, 3]).is_err());
    assert_eq!(measured_ns(&[5, 2, 1000]).unwrap(), 5);
    assert_eq!(measured_ns(&[u64::MAX - 1, u64::MAX]).unwrap(), u64::MAX);
    let rows = inventory();
    assert!(choose(&[], 128, LIMITS, &rows).is_err());
    assert!(choose(&graph(), 128, LIMITS, &[]).is_err());
    for bad in [
        variant(&[], 0, 0, &[]),
        variant(&[], 0, 1, &[(0, 1)]),
        variant(&[], 0, 1, &[(1, 0)]),
        variant(&[], 0, u64::MAX, &[(1, 1)]),
        variant(&[], 0, 1, &[(1, u64::MAX)]),
    ] {
        let mut regions = graph();
        regions[0].variants[0] = bad;
        assert!(choose(&regions, 128, LIMITS, &rows).is_err());
    }
}

#[test]
fn a_large_cartesian_product_cannot_wrap_to_complete_coverage() {
    let node = Region {
        inputs: vec![],
        variants: vec![variant(&[], 0, 1, &[]), variant(&[], 0, 2, &[])],
    };
    let n = usize::BITS as usize;
    let mut row = linked([0, 0, 0]);
    row.choices = vec![0; n];
    let decision = choose(&vec![node; n], 3 * n, LIMITS, &[row]).unwrap();
    assert_eq!(decision.duration_ns, n as u64);
    assert!(!decision.complete);
}
