//! The reference percentiles before selection, verbatim.

use crate::sim_trace_compare::{RANGE_HIGH_QUANTILE, RANGE_LOW_QUANTILE};

/// Robust p05/p95 pair of the finite reference samples.
pub(super) fn robust_reference_percentiles(values: &[f64]) -> Option<(f64, f64)> {
    let mut sorted = values
        .iter()
        .copied()
        .filter(|value| value.is_finite())
        .collect::<Vec<_>>();
    if sorted.is_empty() {
        return None;
    }
    sorted.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
    Some((
        percentile_sorted(&sorted, RANGE_LOW_QUANTILE),
        percentile_sorted(&sorted, RANGE_HIGH_QUANTILE),
    ))
}

pub(super) fn percentile_sorted(sorted: &[f64], quantile: f64) -> f64 {
    if sorted.is_empty() {
        return 0.0;
    }
    if sorted.len() == 1 {
        return sorted[0];
    }
    let clamped = quantile.clamp(0.0, 1.0);
    let position = clamped * (sorted.len() - 1) as f64;
    let lower_idx = position.floor() as usize;
    let upper_idx = position.ceil() as usize;
    if lower_idx == upper_idx {
        return sorted[lower_idx];
    }
    let weight = position - lower_idx as f64;
    sorted[lower_idx] * (1.0 - weight) + sorted[upper_idx] * weight
}
