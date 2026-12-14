//! The comparator's grid and interpolation before the shared grid, verbatim.

use crate::sim_trace_compare::{GRID_DEDUP_EPS, scoring_window};

pub(super) fn shortest_arc(difference: f64) -> f64 {
    difference - std::f64::consts::TAU * (difference / std::f64::consts::TAU).round()
}

pub(super) fn channel_comparison_grid(
    window: Option<(f64, f64)>,
    rumoca_times: &[f64],
    omc_times: &[f64],
    use_step_hold: bool,
) -> Option<Vec<f64>> {
    let (overlap_start, overlap_end) =
        window.or_else(|| scoring_window((rumoca_times, None), (omc_times, None)))?;

    let mut grid = Vec::with_capacity(rumoca_times.len() + omc_times.len() + 2);
    grid.push(overlap_start);
    grid.push(overlap_end);
    grid.extend(
        rumoca_times
            .iter()
            .copied()
            .filter(|&t| t >= overlap_start && t <= overlap_end),
    );
    grid.extend(
        omc_times
            .iter()
            .copied()
            .filter(|&t| t >= overlap_start && t <= overlap_end),
    );
    grid.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
    Some(dedup_grid_times(grid, use_step_hold))
}

pub(super) fn dedup_grid_times(grid: Vec<f64>, merge_numerically_coincident: bool) -> Vec<f64> {
    let mut deduped_grid: Vec<f64> = Vec::with_capacity(grid.len());
    for time in grid {
        if deduped_grid.last().is_some_and(|last| {
            time == *last
                || (merge_numerically_coincident && (time - *last).abs() <= GRID_DEDUP_EPS)
        }) {
            // A certified step-held channel has no continuous path between
            // numerically coincident event coordinates, so its later
            // representative is the settled right limit. A continuous
            // channel is different: `event.next_down()` is material left-limit
            // evidence and coalescing it with `event` would manufacture a
            // linear ramp from the preceding output-grid sample. Continuous
            // grids therefore merge exact duplicates only.
            if let Some(last) = deduped_grid.last_mut() {
                *last = time;
            }
            continue;
        }
        deduped_grid.push(time);
    }
    deduped_grid
}

pub(super) fn interp_linear(times: &[f64], values: &[Option<f64>], t: f64) -> Option<f64> {
    interp_linear_by(times, values, t, |v0, v1| v1 - v0)
}

/// Linear interpolation whose increment from `v0` toward `v1` is
/// `increment(v0, v1)`: the plain difference for a value on the line, the
/// shortest signed arc for an angle.
pub(super) fn interp_linear_by(
    times: &[f64],
    values: &[Option<f64>],
    t: f64,
    increment: impl Fn(f64, f64) -> f64,
) -> Option<f64> {
    if times.len() < 2 || times.len() != values.len() {
        return None;
    }
    if t < times[0] || t > times[times.len() - 1] {
        return None;
    }

    match times.binary_search_by(|probe| probe.partial_cmp(&t).unwrap_or(std::cmp::Ordering::Less))
    {
        Ok(mut idx) => {
            while idx + 1 < times.len() && times[idx + 1] == t {
                idx += 1;
            }
            values.get(idx).copied().flatten()
        }
        Err(right) => {
            if right == 0 {
                return None;
            }
            let left = right - 1;
            if right >= times.len() {
                return values.last().copied().flatten();
            }
            let (t0, t1) = (times[left], times[right]);
            let (Some(v0), Some(v1)) = (values[left], values[right]) else {
                return None;
            };
            if t1 <= t0 {
                return Some(v0);
            }
            let alpha = (t - t0) / (t1 - t0);
            Some(v0 + alpha * increment(v0, v1))
        }
    }
}

pub(super) fn interp_step_hold(times: &[f64], values: &[Option<f64>], t: f64) -> Option<f64> {
    if times.is_empty() || times.len() != values.len() {
        return None;
    }
    if t < times[0] || t > times[times.len() - 1] {
        return None;
    }
    match times.binary_search_by(|probe| probe.partial_cmp(&t).unwrap_or(std::cmp::Ordering::Less))
    {
        Ok(mut idx) => {
            while idx + 1 < times.len() && (times[idx + 1] - t).abs() <= GRID_DEDUP_EPS {
                idx += 1;
            }
            values.get(idx).copied().flatten()
        }
        Err(right) => {
            if right == 0 {
                None
            } else {
                values.get(right - 1).copied().flatten()
            }
        }
    }
}
