// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{
    Step,
    profile::{
        Invocation::{Joined, Split},
        Profile,
    },
    select,
};

const LOCAL: Step<u8> = Step::Local {
    key: 0,
    ready_after: 0,
    publish: false,
};

#[test]
fn same_chain_changes_partition_with_prices() {
    let steps = [LOCAL; 24];
    for (preferred, count) in [(1, 24), (4, 6), (24, 1)] {
        let plan = select(&steps, steps.len(), |span| {
            Some(if span.len() == preferred { 1 } else { 100 })
        })
        .unwrap();
        assert_eq!(plan.spans().len(), count);
        assert_eq!(plan.duration_ns(), count as u64);
        assert!(plan.spans().iter().cloned().flatten().eq(0..steps.len()));
    }
}

#[test]
fn costs_never_see_ineligible_spans() {
    let mut steps = [LOCAL; 12];
    steps[2] = Step::Local {
        key: 0,
        ready_after: 0,
        publish: true,
    };
    steps[6] = Step::Local {
        key: 0,
        ready_after: 5,
        publish: false,
    };
    steps[7] = Step::Separate;
    steps[10] = Step::Local {
        key: 1,
        ready_after: 0,
        publish: false,
    };
    let plan = select(&steps, 12, |range| {
        for cut in [3, 7, 8, 10, 11] {
            assert!(range.end <= cut || range.start >= cut);
        }
        assert!(!range.contains(&6) || range.start >= 5);
        Some(1)
    })
    .unwrap();
    assert_eq!(
        plan.spans(),
        &[0..3, 3..5, 5..7, 7..8, 8..10, 10..11, 11..12]
    );
}

#[test]
fn missing_cost_is_distinct_from_unknown_effects() {
    let steps = [LOCAL; 4];
    let plan = select(&steps, 2, |r| (r.len() == 2).then_some(1)).unwrap();
    assert_eq!(plan.spans(), &[0..2, 2..4]);
    assert!(
        select(&[Step::<u8>::default(); 4], 2, |r| (r.len() == 2)
            .then_some(1))
        .is_none()
    );
    assert!(select(&steps, 1, |_| Some(u64::MAX)).is_none());
    assert!(select(&steps, 0, |_| Some(1)).is_none());
    assert!(
        select(
            &[Step::Local {
                key: 0,
                ready_after: 1,
                publish: true
            }],
            1,
            |_| Some(1)
        )
        .is_none()
    );
}

// Replay one explicit cut mask without the optimizer's cut recurrence.
fn check_mask(
    n: usize,
    bits: usize,
    cuts: usize,
    price: impl Fn(usize, usize) -> u64,
) -> Option<u64> {
    let mut sum = 0;
    let mut start = 0;
    for i in 0..n {
        if i - start >= 4 || (i > 3 && start <= 3) || (bits & (1 << i) != 0 && start + 1 < i) {
            return None;
        }
        if cuts & (1 << i) != 0 || i + 1 == n {
            sum += price(start, i + 1);
            start = i + 1;
        }
    }
    Some(sum)
}

#[test]
fn dynamic_program_matches_enumeration_with_external_dependencies() {
    let n = 8usize;
    for bits in 0..1usize << n {
        let steps: Vec<_> = (0..n)
            .map(|i| Step::Local {
                key: 0,
                ready_after: if bits & (1 << i) != 0 {
                    i.saturating_sub(1)
                } else {
                    0
                },
                publish: i == 3,
            })
            .collect();
        let price = |start: usize, end: usize| ((start * 31 + end * 7 + bits) % 23) as u64;
        let reference = (0..1usize << (n - 1))
            .filter_map(|cuts| check_mask(n, bits, cuts, price))
            .min();
        let result = select(&steps, 4, |r| Some(price(r.start, r.end)));
        assert_eq!(result.map(|plan| plan.duration_ns()), reference);
    }
}

#[test]
fn estimates_cannot_authorize_a_join_across_effects() {
    let profile = Profile::new(4, [(2, 0, 100), (2, 1, 50), (2, 2, 70), (2, 4, 1)]).unwrap();
    let steps = [LOCAL, Step::Separate, LOCAL, LOCAL];
    let plan = profile.schedule(2, &steps).unwrap();
    assert_eq!(plan.duration_ns(), 50 + 100 + 70);
    assert_eq!(plan.invocations(), [Joined(0..1), Split(1), Joined(2..4)]);
    assert!(profile.schedule(1, &steps).is_none());
    let publish = Step::Local {
        key: 0,
        ready_after: 0,
        publish: true,
    };
    assert_eq!(
        profile
            .schedule(2, &[LOCAL, publish, LOCAL, LOCAL])
            .unwrap()
            .invocations(),
        [Joined(0..2), Joined(2..4)]
    );
}

#[test]
fn profiles_cannot_fill_missing_measurements_from_a_different_batch() {
    let profile = Profile::new(2, [(2, 0, 9), (2, 2, 6), (4, 0, 7), (4, 1, 7)]).unwrap();
    assert_eq!(
        profile.schedule(4, &[LOCAL; 2]).unwrap().invocations(),
        [Split(0), Split(1)]
    );
    assert_eq!(
        profile.schedule(2, &[LOCAL; 2]).unwrap().invocations(),
        [Joined(0..2)]
    );
    assert!(Profile::new(1, [(2, 0, 1), (4, 1, 1)]).is_err());
    assert!(Profile::new(1, [(2, 0, 1), (2, 0, 1)]).is_err());
    assert!(Profile::new(1, [(2, 0, 1), (2, 2, 1)]).is_err());
}
