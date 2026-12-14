//! Percentiles by selection are the percentiles of the stable sort, bit for
//! bit (`normalization::robust_reference_percentiles`).
//!
//! The oracle is the previous sort-based code, verbatim.

use super::*;

/// The reference percentiles before selection, verbatim.
mod pre_change;

/// A sample: both zeros, a few repeated levels, infinities, NaN or any value.
fn sample() -> impl Strategy<Value = f64> {
    prop_oneof![
        Just(0.0),
        Just(-0.0),
        Just(1.5),
        Just(-2.0),
        Just(f64::INFINITY),
        Just(f64::NEG_INFINITY),
        Just(f64::NAN),
        -1.0e3..1.0e3f64,
    ]
}

fn bits(pair: Option<(f64, f64)>) -> Option<(u64, u64)> {
    pair.map(|(low, high)| (low.to_bits(), high.to_bits()))
}

proptest! {
    #[test]
    fn selected_percentiles_are_the_sorted_percentiles(values in prop::collection::vec(sample(), 0..300)) {
        prop_assert_eq!(
            bits(robust_reference_percentiles(&values)),
            bits(pre_change::robust_reference_percentiles(&values)),
        );
    }
}

/// The p05 of a reference that is mostly zero of both signs is the zero the
/// stable sort puts at that rank, with that zero's sign.
#[test]
fn a_zero_percentile_keeps_the_sign_the_stable_sort_gives_it() {
    let mut values = vec![-0.0; 10];
    values.extend([0.0; 10]);
    values.extend([1.0; 2]);
    let (low, _) = robust_reference_percentiles(&values).unwrap();
    let (expected, _) = pre_change::robust_reference_percentiles(&values).unwrap();
    assert_eq!(low.to_bits(), expected.to_bits());
    assert!(low.is_sign_negative());
    values.reverse();
    let (low, _) = robust_reference_percentiles(&values).unwrap();
    assert!(low.is_sign_positive());
}

/// Mostly zeros of both signs: where a percentile falls among the zeros, the
/// selection must still give the zero the stable sort puts there.
fn zero_heavy(max_len: usize) -> impl Strategy<Value = Vec<f64>> {
    prop::collection::vec(
        prop_oneof![
            4 => Just(0.0),
            4 => Just(-0.0),
            1 => Just(-1.0),
            1 => Just(1.0),
        ],
        0..max_len,
    )
}

proptest! {
    #[test]
    fn selected_zero_percentiles_keep_the_sorted_sign(values in zero_heavy(2000)) {
        prop_assert_eq!(
            bits(robust_reference_percentiles(&values)),
            bits(pre_change::robust_reference_percentiles(&values)),
        );
    }
}

/// Every rank's order statistic is the stable sort's element at that rank,
/// bit for bit: both endpoints of every percentile, whatever zeros of either
/// sign they fall among, before any interpolation could hide a sign.
fn assert_every_rank_is_the_sorted_element(values: &[f64]) -> Result<(), TestCaseError> {
    use crate::sim_trace_compare::normalization::order_statistic;
    let finite = values
        .iter()
        .copied()
        .filter(|value| value.is_finite())
        .collect::<Vec<_>>();
    let mut sorted = finite.clone();
    sorted.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
    let mut scratch = finite.clone();
    for (rank, expected) in sorted.iter().enumerate() {
        prop_assert_eq!(
            order_statistic(&finite, &mut scratch, rank).to_bits(),
            expected.to_bits(),
            "rank {}",
            rank
        );
    }
    Ok(())
}

proptest! {
    #[test]
    fn every_order_statistic_is_the_sorted_element(values in prop::collection::vec(sample(), 0..300)) {
        assert_every_rank_is_the_sorted_element(&values)?;
    }

    #[test]
    fn every_zero_order_statistic_keeps_the_sorted_sign(values in zero_heavy(400)) {
        assert_every_rank_is_the_sorted_element(&values)?;
    }
}
