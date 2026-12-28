// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::*;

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
