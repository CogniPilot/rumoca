// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::*;
use std::num::NonZeroU64;

fn n(x: u32) -> NonZeroU32 {
    NonZeroU32::new(x).unwrap()
}

fn run(schedule: u8, worlds: u32, elapsed_ns: u64, resident_bytes: u64) -> Trial<u8> {
    Trial {
        schedule,
        worlds,
        elapsed_ns,
        resident_bytes,
    }
}

#[test]
fn batch_and_implementation_are_chosen_together() {
    let model = Profile::fit([
        run(1, 2, 10, 8),
        run(1, 4, 24, 16),
        run(1, 8, 64, 32),
        run(2, 2, 12, 12),
        run(2, 4, 16, 24),
        run(2, 8, 36, 48),
    ])
    .unwrap();
    let search = |goal, bytes| {
        let choices = [2, 4, 8]
            .into_iter()
            .flat_map(|w| model.schedules().map(move |k| (n(w), k)));
        model
            .select(goal, choices, bytes)
            .map(|c| (c.worlds.get(), *c.schedule))
    };
    assert_eq!(search(Objective::Fixed(n(2)), 48), Some((2, 1)));
    assert_eq!(search(Objective::MaxThroughput, 48), Some((4, 2)));
    assert_eq!(search(Objective::MaxThroughput, 23), Some((2, 1)));
    assert_eq!(search(Objective::Fixed(n(4)), 23), Some((4, 1)));
    assert_eq!(search(Objective::Fixed(n(8)), 23), None);
    assert_eq!(search(Objective::Fixed(n(3)), 48), None);
}

#[test]
fn bracket_the_same_implementation_and_interpolate_time_before_normalizing() {
    let model = Profile::fit([run(0, 2, 25, 10), run(0, 6, 55, 22), run(1, 4, 10, 8)]).unwrap();
    assert_eq!(
        model.estimate(&0, n(4)),
        Some(Estimate {
            elapsed_ns: 40,
            resident_bytes: 16,
            allowance_bytes: 6,
            source: Source::Interpolated { lower: 2, upper: 6 },
        })
    );
    assert_eq!(model.estimate(&0, n(7)), None);
    assert_eq!(model.estimate(&1, n(3)), None);
    let choice = model
        .select(Objective::MaxThroughput, [(n(4), &0)], 22)
        .unwrap();
    assert_eq!(choice.ns_per_step(n(5)), 2.);
}

#[test]
fn aggregate_repeats_before_fitting_and_check_all_inputs() {
    let model = Profile::fit([run(1, 4, 6, 14), run(1, 4, 5, 9), run(1, 4, 90, 10)]).unwrap();
    assert_eq!(
        model.estimate(&1, n(4)),
        Some(Estimate {
            elapsed_ns: 6,
            resident_bytes: 14,
            allowance_bytes: 0,
            source: Source::Measured { runs: 3 }
        })
    );
    assert!(Profile::<u8>::fit([]).is_err());
    for bad in [run(0, 0, 1, 1), run(0, 1, 0, 1), run(0, 1, 1, 0)] {
        assert!(Profile::fit([run(0, 1, 7, 3), bad]).is_err());
    }
}

#[test]
fn fit_memory_allowance_only_from_same_schedule_without_charging_direct_runs() {
    let p = Profile::fit([
        run(0, 2, 5, 10),
        run(0, 4, 6, 19),
        run(0, 6, 7, 20),
        run(1, 4, 6, 999),
    ])
    .unwrap();
    let guess = p.estimate(&0, n(3)).unwrap();
    assert_eq!(guess.resident_bytes, 15);
    assert_eq!(guess.allowance_bytes, 4);
    assert!(!guess.fits(18));
    assert!(guess.fits(19));
    assert!(p.estimate(&0, n(4)).unwrap().fits(19));
    let mut large = guess;
    large.resident_bytes = u64::MAX;
    assert!(!large.fits(u64::MAX));
}

#[test]
fn ranking_preserves_a_one_nanosecond_difference_and_ties_use_memory_then_size_then_key() {
    let m = u32::MAX;
    let model = Profile::fit([
        run(1, m, u64::MAX, 1),
        run(2, m, u64::MAX - 1, 9),
        run(3, 1, 10, 2),
        run(3, 2, 20, 2),
        run(4, 2, 20, 1),
        run(5, 2, 20, 1),
    ])
    .unwrap();
    let pick = |a, b| {
        let c = model.select(Objective::MaxThroughput, [a, b], 10).unwrap();
        (c.worlds.get(), *c.schedule)
    };
    assert_eq!(pick((n(m), &1), (n(m), &2)), (m, 2));
    assert_eq!(pick((n(2), &3), (n(1), &3)), (1, 3));
    assert_eq!(pick((n(1), &3), (n(2), &4)), (2, 4));
    assert_eq!(pick((n(2), &5), (n(2), &4)), (2, 4));
}

#[test]
fn sparse_cache_toggle_keeps_time_per_variant_and_enforces_the_budget() {
    let mut p = Profile::fit([run(0, 8, 180, 140), run(1, 4, 120, 132)]).unwrap();
    let fixed = NonZeroU64::new(100);
    assert!(!p.pair(&0, &1, fixed, None).unwrap());
    assert!(p.estimate(&0, n(6)).is_none());
    assert!(p.pair(&0, &1, fixed, NonZeroU64::new(3)).unwrap());
    // Unseen at either setting. Shared bytes are 100 + 5 n, plus 3 n cached.
    let off = p.estimate(&0, n(6)).unwrap();
    let on = p.estimate(&1, n(6)).unwrap();
    assert_eq!(
        (off.elapsed_ns, off.resident_bytes, off.allowance_bytes),
        (160, 130, 10)
    );
    assert_eq!(
        (on.elapsed_ns, on.resident_bytes, on.allowance_bytes),
        (130, 148, 0)
    );
    assert!(p.estimate(&0, n(3)).is_none());
    assert!(p.estimate(&1, n(9)).is_none());
    let options = [(n(6), &0), (n(6), &1), (n(8), &0)];
    let pick = |budget| {
        p.select(Objective::MaxThroughput, options, budget)
            .map(|c| (c.worlds.get(), *c.schedule))
    };
    assert_eq!(pick(139), None);
    assert_eq!(pick(140), Some((8, 0)));
    assert_eq!(pick(148), Some((6, 1)));
    assert!(p.pair(&0, &1, fixed, None).is_err());
}

#[test]
fn infer_the_delta_only_from_paired_counts_and_preserve_direct_brackets() {
    let mut p = Profile::fit([
        run(0, 4, 152, 120),
        run(1, 4, 132, 132),
        run(0, 8, 180, 140),
        run(1, 12, 206, 196),
        run(2, 10, 800, 960),
    ])
    .unwrap();
    let a = p.estimate(&0, n(6)).unwrap();
    let b = p.estimate(&1, n(12)).unwrap();
    let fixed = None;
    assert!(p.pair(&0, &1, fixed, None).unwrap());
    assert_eq!(p.estimate(&0, n(6)), Some(a));
    assert_eq!(p.estimate(&1, n(12)), Some(b));
    let held = p.estimate(&0, n(10)).unwrap();
    assert_eq!((held.elapsed_ns, held.resident_bytes), (223, 150));
    assert_eq!(
        held.source,
        Source::Paired {
            lower: 8,
            upper: 12,
            anchor: 4,
            extra_bytes_per_world: 3,
            fixed_update_ns: None
        }
    );
    assert!(p.estimate(&2, n(8)).is_none());
}

#[test]
fn paired_costs_reject_inconsistent_inputs_and_do_not_wrap() {
    let mut p = Profile::fit([run(0, 8, 160, 140), run(1, 2, u64::MAX, 132)]).unwrap();
    let one = NonZeroU64::new(1).unwrap();
    assert!(p.pair(&0, &0, Some(one), Some(one)).is_err());
    assert!(
        p.pair(&0, &1, Some(one), NonZeroU64::new(u64::MAX))
            .is_err()
    );
    assert!(p.pair(&0, &1, NonZeroU64::new(160), Some(one)).is_err());
    assert!(p.pair(&0, &1, Some(one), Some(one)).unwrap());
    assert!(p.estimate(&1, n(6)).is_none());
}

#[test]
fn slower_cache_and_unrepresentable_timing_are_not_assumed_to_be_wins() {
    let mut p = Profile::fit([run(0, 1, 10, 8), run(1, 1, 14, 12), run(0, 4, 40, 20)]).unwrap();
    assert!(p.pair(&0, &1, None, None).unwrap());
    let expected = p.estimate(&1, n(3)).unwrap();
    assert_eq!(expected.elapsed_ns, 42);
    let best = p
        .select(Objective::Fixed(n(3)), [(n(3), &0), (n(3), &1)], 35)
        .unwrap();
    assert_eq!(*best.schedule, 0);

    let mut bad = Profile::fit([run(0, 1, 100, 8), run(1, 1, 10, 12), run(0, 4, 40, 20)]).unwrap();
    assert!(bad.pair(&0, &1, None, None).unwrap());
    assert!(bad.estimate(&1, n(3)).is_none());
}

#[test]
fn measured_spreads_are_reserved_and_missing_keys_cannot_supply_a_delta() {
    let mut p = Profile::fit([
        run(0, 2, 10, 20),
        run(1, 2, 8, 35),
        run(0, 4, 20, 40),
        run(1, 4, 16, 64),
        run(0, 6, 30, 60),
    ])
    .unwrap();
    assert!(p.pair(&0, &1, None, NonZeroU64::new(6)).unwrap());
    // The two-world toggle differs by three extra bytes. The adjusted
    // common points [23, 40, 60] have an interior error of two bytes.
    let e = p.estimate(&1, n(5)).unwrap();
    assert_eq!((e.resident_bytes, e.allowance_bytes), (80, 5));
    assert!(!e.fits(84));
    assert!(e.fits(85));
    assert!(!p.pair(&2, &3, None, None).unwrap());
}

#[test]
fn layout_predictions_are_local_and_never_become_measurements() {
    let mut model = Profile::fit([run(0, 4, 12, 8), run(0, 8, 24, 16)]).unwrap();
    model.project_layout(run(0, 4, 1, 2), 0, 3).unwrap();
    model.project_layout(run(1, 4, 8, 7), 2, 14).unwrap();
    model.project_layout(run(1, 8, 19, 15), 2, 9).unwrap();
    assert!(model.project_layout(run(1, 4, 8, 7), 2, 14).is_err());
    assert!(model.project_layout(run(1, 5, 8, 7), 0, 0).is_err());
    assert_eq!(model.estimate(&0, n(4)).unwrap().elapsed_ns, 12);
    assert_eq!(model.estimate(&1, n(6)), None);
    let select = |b| {
        model
            .select(Objective::Fixed(n(4)), [(n(4), &0), (n(4), &1)], b)
            .unwrap()
    };
    assert_eq!(*select(8).schedule, 0);
    assert_eq!(
        select(9).estimate.source,
        Source::Layout { evaluations: 14 }
    );
    assert!(
        !model
            .pair(&0, &1, NonZeroU64::new(1), NonZeroU64::new(2))
            .unwrap()
    );
}

#[test]
fn timing_fit_changes_only_interpolated_times_and_preserves_capacity() {
    let profile = Profile::fit([run(1, 2, 10, 4), run(1, 4, 24, 8)]).unwrap();
    let choose = |bytes| {
        profile.select_with_timing(
            Objective::MaxThroughput,
            [2, 3, 4, 5].map(|count| (n(count), &1)),
            bytes,
            |worlds, key, linear| {
                assert_eq!((worlds.get(), *key, linear), (3, 1, 17));
                11
            },
        )
    };
    let winner = choose(8).unwrap();
    assert_eq!(winner.worlds, n(3));
    assert_eq!(winner.estimate.elapsed_ns, 11);
    assert_eq!(winner.estimate.allowance_bytes, 2);
    assert_eq!(choose(7).unwrap().worlds, n(2));
    assert!(choose(3).is_none());
}
