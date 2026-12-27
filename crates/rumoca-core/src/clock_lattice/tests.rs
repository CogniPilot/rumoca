use super::*;
use crate::SourceId;

fn span() -> Span {
    Span::from_offsets(SourceId::from_source_name(file!()), 0, 1)
}

fn rational(num: i64, den: i64) -> ClockRational {
    ClockRational::new(num, den).expect("test rational must reduce")
}

fn rational128(num: i128, den: i128) -> ClockRational {
    ClockRational::new(num, den).expect("test rational must reduce")
}

fn lattice(period: ClockRational, phase: ClockRational) -> ClockLattice {
    ClockLattice::new(period, phase).expect("test lattice must be positive")
}

#[test]
fn simulation_start_relative_schedule_resolves_once_at_the_runtime_boundary() {
    let schedule =
        PeriodicClockSchedule::simulation_start_relative(lattice(rational(1, 4), rational(1, 4)))
            .expect("relative schedule is valid");
    let resolved = schedule
        .resolve_at(2.0)
        .expect("finite start time is exactly representable");
    assert_eq!(resolved.anchor(), ClockPhaseAnchor::Absolute);
    assert_eq!(resolved.lattice().period(), Ok(rational(1, 4)));
    assert_eq!(resolved.lattice().phase(), rational(9, 4));
}

#[test]
fn rationals_reduce_and_normalize_denominator_sign() {
    let value = rational(6, -8);
    assert_eq!(value.numerator(), -3);
    assert_eq!(value.denominator(), 4);
}

#[test]
fn decimal_seconds_recover_their_short_rational_form() {
    assert_eq!(ClockRational::from_seconds(0.1), Ok(rational(1, 10)));
    assert_eq!(ClockRational::from_seconds(1.0e-4), Ok(rational(1, 10_000)));
    assert_eq!(ClockRational::from_seconds(0.025), Ok(rational(1, 40)));
    assert_eq!(ClockRational::from_seconds(-0.375), Ok(rational(-3, 8)));
    assert_eq!(ClockRational::from_seconds(0.0), Ok(ClockRational::ZERO));
}

#[test]
fn seconds_round_trip_is_faithful_not_merely_close() {
    // 0.1 * 3 is a different double from 3/10; the rationalization must not
    // silently collapse the two.
    let drifted = 0.1_f64 * 3.0;
    assert_ne!(drifted, 0.3_f64);
    let recovered = ClockRational::from_seconds(drifted).expect("finite value is representable");
    assert_ne!(recovered, rational(3, 10));
    assert_eq!(recovered.to_f64(), drifted);
}

#[test]
fn large_and_small_finite_seconds_round_trip_exactly() {
    let large = ClockRational::from_seconds(1.0e20).expect("1e20 must fit i128");
    let small = ClockRational::from_seconds(1.0e-20).expect("1e-20 must fit i128");

    assert_eq!(large, rational128(100_000_000_000_000_000_000, 1));
    assert!(
        small.denominator() > i128::from(i64::MAX),
        "the regression boundary must require the widened representation"
    );
    assert_eq!(large.to_f64(), 1.0e20);
    assert_eq!(small.to_f64(), 1.0e-20);
}

#[test]
fn non_finite_seconds_are_rejected() {
    assert_eq!(
        ClockRational::from_seconds(f64::NAN),
        Err(ClockLatticeErrorKind::NonFiniteSeconds)
    );
    assert_eq!(
        ClockRational::from_seconds(f64::INFINITY),
        Err(ClockLatticeErrorKind::NonFiniteSeconds)
    );
}

#[test]
fn super_sample_then_sub_sample_returns_the_original_clock() {
    // MLS §16.5.2: superSample(u, 3) and subSample(., 3) are exact inverse
    // integer relations, so the composed clock must be identical to `u`.
    let base = lattice(rational(7, 1000), ClockRational::ZERO);
    let composed = base
        .super_sample(3)
        .and_then(|clock| clock.sub_sample(3))
        .expect("integer composition must stay exact");

    assert_eq!(composed, base);
    assert_eq!(composed.period_seconds(), base.period_seconds());

    // The same chain in f64 does not come back to the starting period.
    let drifted = base.period_seconds() / 3.0 * 3.0;
    assert_ne!(drifted, base.period_seconds());
}

#[test]
fn long_composition_chain_is_exact_where_f64_is_not() {
    let base = lattice(rational(1, 10), ClockRational::ZERO);
    let mut composed = base;
    let mut drifted = base.period_seconds();
    for factor in [3, 7, 11, 13] {
        composed = composed.super_sample(factor).expect("exact super sample");
        drifted /= factor as f64;
    }
    for factor in [3, 7, 11, 13] {
        composed = composed.sub_sample(factor).expect("exact sub sample");
        drifted *= factor as f64;
    }

    assert_eq!(composed, base);
    assert_ne!(drifted, base.period_seconds());
}

#[test]
fn rationally_equal_clocks_from_different_chains_tick_together() {
    // subSample(Clock(0.1), 3) and Clock(3, 10) are the same clock; their naive
    // f64 periods differ.
    let derived = lattice(rational(1, 10), ClockRational::ZERO)
        .sub_sample(3)
        .expect("exact sub sample");
    let declared = ClockLattice::from_interval_counter(3, 10).expect("MLS §16.3 rational clock");

    assert_ne!(0.1_f64 * 3.0, 3.0 / 10.0);
    assert_eq!(derived, declared);
    assert_eq!(derived.period_seconds(), declared.period_seconds());
}

#[test]
fn shift_and_back_sample_are_exact_inverses() {
    let base = lattice(rational(1, 10), ClockRational::ZERO);
    let shifted = base.shift_sample(1, 3).expect("exact shift");
    assert_eq!(shifted.phase(), rational(1, 30));
    assert_eq!(shifted.period(), base.period());

    let restored = shifted.back_sample(1, 3).expect("exact back sample");
    assert_eq!(restored, base);
}

#[test]
fn shift_by_a_whole_period_preserves_period_and_exact_phase() {
    let base = lattice(rational(1, 10), ClockRational::ZERO);
    let shifted = base.shift_sample(2, 1).expect("exact shift");

    assert_ne!(shifted, base);
    assert_eq!(shifted.period(), base.period());
    assert_eq!(shifted.phase(), rational(1, 5));
}

#[test]
fn half_period_shift_has_exact_phase() {
    let base = lattice(rational(1, 10), ClockRational::ZERO);
    let shifted = base.shift_sample(1, 2).expect("exact shift");

    assert_eq!(shifted.period(), base.period());
    assert_eq!(shifted.phase(), rational(1, 20));
}

#[test]
fn long_horizon_tick_grid_does_not_drift() {
    let clock = lattice(rational(1, 1000), ClockRational::ZERO);
    let period = clock.period_seconds();
    let mut accumulated = 0.0_f64;
    let mut drift_seen = false;
    for index in 0..1_000_000i64 {
        if index % 100_000 == 0 {
            let exact = clock.tick_time_seconds(index).expect("exact tick time");
            assert_eq!(exact, index as f64 / 1000.0);
            drift_seen |= accumulated != exact;
        }
        accumulated += period;
    }
    assert!(drift_seen, "f64 accumulation must drift off the exact grid");

    // A single f64 multiply is no better than accumulation at this horizon.
    assert_eq!(clock.tick_time_seconds(999_983), Ok(999.983));
    assert_ne!(999_983.0_f64 * period, 999.983);
}

#[test]
fn tick_time_with_phase_is_exact() {
    let clock = lattice(rational(1, 10), rational(1, 20));
    assert_eq!(clock.tick_time(2), Ok(rational(1, 4)));
}

#[test]
fn accumulated_factor_and_tick_index_support_two_to_the_sixty_third() {
    let boundary = 1i128 << 63;
    let base = lattice(ClockRational::ONE, ClockRational::ZERO);
    let slow = base
        .sub_sample(1i64 << 32)
        .and_then(|clock| clock.sub_sample(1i64 << 31))
        .expect("CLK-017 requires accumulated factor 2^63");

    assert_eq!(slow.period(), Ok(ClockRational::integer(boundary)));
    assert_eq!(
        base.tick_time(boundary),
        Ok(ClockRational::integer(boundary))
    );
}

#[test]
fn non_positive_periods_and_factors_are_rejected() {
    assert_eq!(
        ClockLattice::new(ClockRational::ZERO, ClockRational::ZERO),
        Err(ClockLatticeErrorKind::NonPositivePeriod)
    );
    let clock = lattice(ClockRational::ONE, ClockRational::ZERO);
    assert_eq!(
        clock.sub_sample(0),
        Err(ClockLatticeErrorKind::NonPositiveFactor)
    );
    assert_eq!(
        clock.super_sample(-2),
        Err(ClockLatticeErrorKind::NonPositiveFactor)
    );
    assert_eq!(
        clock.shift_sample(1, 0),
        Err(ClockLatticeErrorKind::NonPositiveFactor)
    );
    assert_eq!(
        ClockLattice::from_interval_counter(0, 10),
        Err(ClockLatticeErrorKind::NonPositiveFactor)
    );
}

#[test]
fn overflowing_composition_reports_a_spanned_error_instead_of_wrapping() {
    let clock = lattice(rational128(i128::MAX / 2 + 1, 1), ClockRational::ZERO);
    let kind = clock
        .sub_sample(2)
        .expect_err("a product above i128::MAX must not wrap");

    assert_eq!(kind, ClockLatticeErrorKind::IntegerOverflow);
    let spanned = kind.at(span());
    assert_eq!(spanned.span, span());
    assert_eq!(
        spanned.to_string(),
        "exact clock lattice arithmetic overflowed 128-bit integers"
    );
}

#[test]
fn overflowing_super_sample_reports_overflow() {
    let clock = lattice(rational128(1, i128::MAX / 2 + 1), ClockRational::ZERO);
    assert_eq!(
        clock.super_sample(2),
        Err(ClockLatticeErrorKind::IntegerOverflow)
    );
}

#[test]
fn multiplication_cross_cancels_before_checked_products() {
    let left = rational128(i128::MAX, 2);
    let right = rational128(2, i128::MAX);
    assert_eq!(left.checked_mul(right), Ok(ClockRational::ONE));

    let quotient_left = rational128(i128::MIN, i128::MAX);
    let quotient_right = rational128(i128::MIN, i128::MAX);
    assert_eq!(
        quotient_left.checked_div(quotient_right),
        Ok(ClockRational::ONE)
    );
}

#[test]
fn same_denominator_addition_reduces_before_narrowing() {
    let half_max = rational128(i128::MAX, 2);
    assert_eq!(
        half_max.checked_add(half_max),
        Ok(ClockRational::integer(i128::MAX))
    );
    assert_eq!(
        half_max.checked_sub(rational128(-i128::MAX, 2)),
        Ok(ClockRational::integer(i128::MAX))
    );
}

#[test]
fn back_sample_before_the_base_clock_start_is_an_error() {
    // MLS §16.5.2 Operator 16.12: "It is an error if the clock of y starts
    // before the base-clock of u." A zero-phase clock cannot be shifted back.
    let clock = lattice(rational(1, 10), ClockRational::ZERO);
    assert_eq!(
        clock.back_sample(1, 1),
        Err(ClockLatticeErrorKind::ClockStartsBeforeBaseClock)
    );
    // Even a fraction of one interval is an error at zero phase.
    assert_eq!(
        clock.back_sample(1, 3),
        Err(ClockLatticeErrorKind::ClockStartsBeforeBaseClock)
    );

    // A clock already shifted forward may be shifted back to, but not past,
    // tick zero.
    let shifted = clock.shift_sample(2, 3).expect("forward shift is exact");
    assert_eq!(
        shifted.back_sample(2, 3).map(ClockLattice::phase),
        Ok(ClockRational::ZERO)
    );
    assert_eq!(
        shifted.back_sample(3, 3),
        Err(ClockLatticeErrorKind::ClockStartsBeforeBaseClock)
    );
    assert_eq!(
        ClockLatticeErrorKind::ClockStartsBeforeBaseClock
            .at(span())
            .to_string(),
        "backSample would start the clock before its base clock (MLS §16.5.2)"
    );
}

#[test]
fn subtraction_of_the_minimum_integer_is_reported_not_wrapped() {
    let extreme = ClockRational::integer(i128::MIN);
    assert_eq!(
        ClockRational::ZERO.checked_sub(extreme),
        Err(ClockLatticeErrorKind::IntegerOverflow)
    );
}

#[test]
fn division_by_zero_is_reported() {
    assert_eq!(
        ClockRational::ONE.checked_div(ClockRational::ZERO),
        Err(ClockLatticeErrorKind::ZeroDenominator)
    );
    assert_eq!(
        ClockRational::new(1, 0),
        Err(ClockLatticeErrorKind::ZeroDenominator)
    );
}

#[test]
fn rational_ordering_is_exact_without_overflowing_cross_products() {
    assert!(rational(1, 3) < rational(1, 2));
    assert!(rational(-1, 3) < ClockRational::ZERO);
    assert_eq!(rational(2, 4), rational(1, 2));

    let almost_one = rational128(i128::MAX - 1, i128::MAX);
    assert!(almost_one < ClockRational::ONE);
    assert!(rational128(i128::MIN, i128::MAX) < rational(-1, 1));
}

#[test]
fn denominator_above_positive_i128_range_is_reported() {
    assert_eq!(
        ClockRational::new(1, i128::MIN),
        Err(ClockLatticeErrorKind::IntegerOverflow)
    );
}

#[test]
fn large_finite_intervals_keep_their_second_tick_and_anchor() {
    for period in [2.0_f64.powi(127), 1e60, f64::MAX] {
        let clock = ClockLattice::from_seconds(period, 0.125).unwrap();
        assert_eq!(clock.period_seconds(), period);
        assert_eq!(clock.period(), Err(ClockLatticeErrorKind::IntegerOverflow));
        assert_eq!(clock.tick_time(0), Ok(rational(1, 8)));
        assert_eq!(clock.tick_time_seconds(1), Ok(period));
        assert_eq!(
            clock.period_decimal_parts(),
            (format!("{period:.0}"), "1".into())
        );
        let schedule = PeriodicClockSchedule::simulation_start_relative(clock)
            .unwrap()
            .resolve_at(0.25)
            .unwrap();
        assert_eq!(schedule.lattice().tick_time_seconds(0), Ok(0.375));
        assert_eq!(schedule.lattice().tick_time_seconds(1), Ok(period));
        let bytes = bincode::serialize(&schedule).unwrap();
        assert_eq!(
            bincode::deserialize::<PeriodicClockSchedule>(&bytes).unwrap(),
            schedule
        );
        let json = serde_json::to_string(&schedule).unwrap();
        assert_eq!(
            serde_json::from_str::<PeriodicClockSchedule>(&json).unwrap(),
            schedule
        );
    }
    let clock = ClockLattice::from_seconds(f64::MAX, 0.0).unwrap();
    assert_eq!(
        clock.tick_time_seconds(2),
        Err(ClockLatticeErrorKind::IntegerOverflow)
    );
}

#[test]
fn wide_tick_rounds_only_after_applying_the_phase() {
    let clock = ClockLattice::from_seconds(2.0_f64.powi(127), 0.0).unwrap();
    let clock = clock
        .with_phase(ClockRational::integer(-i128::MAX))
        .unwrap();
    assert_eq!(clock.tick_time_seconds(1), Ok(1.0));
}

#[test]
fn wire_rejects_spurious_or_out_of_range_period_scales() {
    let clock = ClockLattice::from_seconds(1e60, 0.0).unwrap();
    let mut raw = serde_json::to_value(clock).unwrap();
    for shift in [1, 74, 972, u16::MAX] {
        raw["period_shift"] = shift.into();
        assert!(serde_json::from_value::<ClockLattice>(raw.clone()).is_err());
    }
    raw["period_shift"] = 75.into();
    raw["period"]["num"] = 1.into();
    assert!(serde_json::from_value::<ClockLattice>(raw).is_err());
}
