// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Separate integration differences from floor-guard changes at fixed poses.
use super::{CUmodule, CudaDriver, LANES, N, POINTS, Result, window};

type Frame = [f32; 2 * LANES];

pub(in super::super) fn changes(points: &[f32]) -> [u32; N] {
    let mut flags = [0; N];
    for pair in points.as_chunks::<{ 2 * LANES }>().0.windows(2) {
        let [x, y] = pair else { unreachable!() };
        for i in 0..LANES {
            if (x[2 * i] < 0.) != (y[2 * i] < 0.) {
                flags[i / POINTS] |= 1 << (i % POINTS);
            }
        }
    }
    flags
}

pub(in super::super) fn screen(
    driver: &CudaDriver,
    module: CUmodule,
    points: &[f32],
    truth: &[u32; N],
) -> Result<[u32; N]> {
    let rows = points.as_chunks::<{ 2 * LANES }>().0;
    let ticks = rows.len() - 1;
    let mut flags = [0u32; N];
    let mut ns = 0;
    for pair in rows.windows(2) {
        let trial = window(driver, module, &pair[0], &pair[1], 0.02 / ticks as f32)?;
        ns += trial.times[2];
        for (i, entry) in trial.localized.as_chunks::<4>().0.iter().enumerate() {
            if entry[1] > 0. {
                flags[i / POINTS] |= 1 << (i % POINTS);
            }
        }
    }
    let missed = flags
        .iter()
        .zip(truth)
        .filter(|(v, t)| **t & !**v != 0)
        .count();
    let extra = flags
        .iter()
        .zip(truth)
        .filter(|(v, t)| **v & !**t != 0)
        .count();
    let clear = flags.iter().filter(|v| **v == 0).count();
    let unsafe_clear = flags
        .iter()
        .zip(truth)
        .filter(|(v, t)| **v == 0 && **t != 0)
        .count();
    println!(
        "screen ticks={ticks} clear={clear} clear_with_fine_change={unsafe_clear} missing_worlds={missed} extra_worlds={extra} screened_ns={ns}"
    );
    Ok(flags)
}

#[derive(Default)]
struct Events {
    actual: usize,
    hidden: usize,
    recovered: usize,
    missing: usize,
    extra: usize,
    outside: usize,
    sample_end: Vec<f32>,
    localized: Vec<f32>,
    ns: [u128; 3],
}

fn bracket(gaps: impl Iterator<Item = f32>, dt: f32) -> Option<(f32, f32)> {
    let mut gaps = gaps;
    let mut a = gaps.next()?;
    for (i, b) in gaps.enumerate() {
        if (a < 0.) != (b < 0.) {
            let fraction = a / (a - b);
            return Some((i as f32 * dt, (i as f32 + fraction) * dt));
        }
        a = b;
    }
    None
}

fn p95(values: &mut [f32]) -> f32 {
    if values.is_empty() {
        return f32::NAN;
    }
    values.sort_unstable_by(f32::total_cmp);
    values[(values.len() * 95).div_ceil(100) - 1] * 1e6
}

impl Events {
    fn add(&mut self, samples: &[Frame], h: f32, lane: usize, sampled: bool, root: &[f32; 4]) {
        let dt = h / (samples.len() - 1) as f32;
        let candidate = root[1] > 0.;
        let anchor = bracket(samples.iter().map(|r| r[2 * lane]), dt);
        let Some((lower, reference)) = anchor else {
            self.extra += usize::from(candidate);
            return;
        };
        self.actual += 1;
        self.hidden += usize::from(!sampled);
        self.recovered += usize::from(!sampled && candidate);
        if !candidate {
            self.missing += 1;
            return;
        }
        self.outside += usize::from(root[0] < lower || root[0] > lower + dt);
        if sampled {
            self.sample_end.push((h - reference).abs());
            self.localized.push((root[0] - reference).abs());
        }
    }

    fn report(&mut self, ticks: usize) {
        println!(
            "same path ticks={ticks} changed={} hidden={} recovered={} missed={} extra={} outside_first_bracket={} matched={} end_p95_us={:.3} root_p95_us={:.3} signs_ns={} roots_ns={} screened_ns={}",
            self.actual,
            self.hidden,
            self.recovered,
            self.missing,
            self.extra,
            self.outside,
            self.localized.len(),
            p95(&mut self.sample_end),
            p95(&mut self.localized),
            self.ns[0],
            self.ns[1],
            self.ns[2]
        );
    }
}

// Downsample just the checks, keeping all knots on the fine trajectory.
// Linear interpolation within the first fine sign bracket gives a timing
// reference. The bracket itself carries no sub-tick accuracy guarantee.
pub(in super::super) fn same_path(
    driver: &CudaDriver,
    module: CUmodule,
    points: &[f32],
    ticks: usize,
) -> Result<()> {
    let (rows, rem) = points.as_chunks::<{ 2 * LANES }>();
    if !rem.is_empty()
        || ticks == 0
        || rows.len() <= ticks
        || !(rows.len() - 1).is_multiple_of(ticks)
    {
        return Err("incomplete trajectory for floor comparison".into());
    }
    let step = (rows.len() - 1) / ticks;
    let h = 0.02 / ticks as f32;
    let mut results = Events::default();
    for k in 0..ticks {
        let group = &rows[k * step..=k * step + step];
        let trial = window(driver, module, &group[0], &group[step], h)?;
        for (total, ns) in results.ns.iter_mut().zip(trial.times) {
            *total += ns;
        }
        for (lane, root) in trial.localized.as_chunks::<4>().0.iter().enumerate() {
            results.add(group, h, lane, trial.sampled[4 * lane + 1] > 0., root);
        }
    }
    results.report(ticks);
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn uses_the_first_transition_even_with_matching_endpoints() {
        assert_eq!(bracket([1., -1., 1.].into_iter(), 1.), Some((0., 0.5)));
        assert_eq!(bracket([1., 0., 1.].into_iter(), 1.), None);
        assert_eq!(bracket([1., 0., -1.].into_iter(), 1.), Some((1., 1.)));
        assert_eq!(bracket([-1., 0., 1.].into_iter(), 1.), Some((0., 1.)));
    }
    #[test]
    fn aligned_lanes_keep_their_own_histories() {
        let mut rows = vec![1.0; 6 * LANES];
        rows[2 * LANES + 2 * (POINTS + 3)] = -1.;
        rows[2 * LANES + 1] = -1.;
        rows[4 * LANES + 2 * POINTS] = -0.1;
        let flags = changes(&rows);
        assert_eq!(flags[0], 0);
        assert_eq!(flags[1], 9);
        assert!(flags[2..].iter().all(|v| *v == 0));
    }
}
