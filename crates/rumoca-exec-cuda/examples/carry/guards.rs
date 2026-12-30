// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Time floor guard evaluation on the same verified five poses per interval.
//! These are retrospective Hermite estimates, never used to advance the plant.
pub(super) mod screen;

use super::{Capture, INPUT, N, Path, Result, starts::upload, status};
use crate::g1_plant::Pool;
use rumoca_exec_cuda::{
    CUdeviceptr, CUmodule, CUstream, CudaDriver, CudaGraph, CudaKernelArgument as Arg,
    CudaKernelStage,
};

const POINTS: usize = 28;
const LANES: usize = N * POINTS;
const TICKS: usize = 4;
const SAMPLES: usize = 41;
const WARMUP: usize = 8;

fn graph<'a>(
    driver: &'a CudaDriver,
    module: CUmodule,
    kernel: &str,
    pointers: &[CUdeviceptr],
    n: usize,
) -> Result<CudaGraph<'a>> {
    let n = u32::try_from(n)?;
    let mut args: Vec<_> = pointers.iter().copied().map(Arg::Address).collect();
    args.push(Arg::Unsigned(n));
    let stage = CudaKernelStage {
        function: driver.get_function(module, kernel)?,
        grid: [n.div_ceil(128), 1, 1],
        block: [128, 1, 1],
        shared_bytes: 0,
        arguments: &args,
        predecessors: &[],
    };
    // SAFETY: All three signatures take complete rows, status and a lane limit.
    // measure waits for completion before the pool drops the associated buffers.
    Ok(unsafe { driver.build_kernel_graph(&[stage])? })
}

pub(super) fn measure<const M: usize>(
    driver: &CudaDriver,
    graphs: &[CudaGraph<'_>; M],
) -> Result<[u128; M]> {
    let mut timer = driver.graph_timer()?;
    let mut samples = [[0u128; SAMPLES]; M];
    for round in 0..WARMUP + SAMPLES {
        for k in 0..M {
            let i = (k + round) % M;
            // SAFETY: The caller owns the arguments throughout the synchronous measurement.
            let dt = unsafe { timer.measure(&graphs[i], CUstream::null())? };
            if round >= WARMUP {
                samples[i][round - WARMUP] = dt.as_nanos();
            }
        }
    }
    Ok(samples.map(|mut t| {
        t.sort_unstable();
        t[SAMPLES / 2]
    }))
}

pub(super) fn endpoints(
    driver: &CudaDriver,
    module: CUmodule,
    data: &Capture,
    states: &[Vec<f32>],
    width: usize,
) -> Result<Vec<f32>> {
    if width < 84 || states.iter().any(|x| x.len() != width * N) {
        return Err("invalid guard pose matrix".into());
    }
    let mut points = Vec::with_capacity(2 * LANES * (states.len() + 1));
    let mut pool = Pool::new(driver, N);
    let x = pool.rows(84 * 4)?;
    let out = pool.rows(2 * POINTS * 4)?;
    let flags = pool.rows(4)?;
    let graph = [graph(
        driver,
        module,
        "floor_endpoints",
        &[x, out, flags],
        N,
    )?];
    for tick in 0..=states.len() {
        let (source, stride) = if tick == 0 {
            (&data.inputs, INPUT)
        } else {
            (&states[tick - 1], width)
        };
        let poses: Vec<_> = source
            .chunks_exact(stride)
            .flat_map(|r| r[..84].iter().copied())
            .collect();
        driver.copy_h2d(x, &poses)?;
        let [dt] = measure(driver, &graph)?;
        status(driver, flags, N)?;
        println!("foot endpoints tick={tick} worlds={N} median_ns={dt}");
        let mut result = vec![f32::NAN; 2 * LANES];
        driver.copy_d2h(&mut result, out)?;
        if !result.iter().all(|x| x.is_finite()) {
            return Err("non-finite endpoint or velocity".into());
        }
        points.extend(result);
    }
    Ok(points)
}

struct Window {
    sampled: Vec<f32>,
    localized: Vec<f32>,
    times: [u128; 3],
    skipped: usize,
    max_residual: f64,
}

// Evaluate the same curve with a different basis in binary64. The
// derivative is a quadratic Bernstein polynomial so its three control
// coefficients bound the gap change over the requested time tolerance.
fn check_root(x: &[f32], y: &[f32], h: f32, event: &[f32]) -> Result<f64> {
    if !matches!(event[1], 0.0 | 1.0)
        || !matches!(event[3], 0.0 | 1.0)
        || event[3] > event[1]
        || !(0.0..=h).contains(&event[0])
        || (event[3] > 0.0 && event[2].abs() <= 1e-5)
    {
        return Err(format!("invalid floor guard result {event:?}").into());
    }
    if event[1] == 0.0 {
        return Ok(0.0);
    }
    let (a, b, va, vb, dt) = (
        f64::from(x[0]),
        f64::from(y[0]),
        f64::from(x[1]),
        f64::from(y[1]),
        f64::from(h),
    );
    let t = f64::from(event[0]) / dt;
    let u = 1.0 - t;
    let gap =
        u * u * ((1.0 + 2.0 * t) * a + t * dt * va) + t * t * ((1.0 + 2.0 * u) * b - u * dt * vb);
    let limit = va
        .abs()
        .max(vb.abs())
        .max((3.0 * (b - a) / dt - va - vb).abs());
    let roundoff =
        32.0 * f64::from(f32::EPSILON) * (a.abs() + b.abs() + dt * (va.abs() + vb.abs()));
    if gap.abs() > 1e-7 + 1e-7 * limit + roundoff {
        return Err(format!("event outside guard tolerance: residual={gap:e}, {event:?}").into());
    }
    Ok(gap.abs())
}

fn validate_events(a: &[f32], b: &[f32], h: f32, events: &[f32], flags: &[f32]) -> Result<f64> {
    let mut peak = 0.0_f64;
    for i in 0..LANES {
        let x = &a[2 * i..2 * i + 2];
        let y = &b[2 * i..2 * i + 2];
        let change = (x[0] < 0.0) != (y[0] < 0.0);
        if flags[4 * i + 1] != f32::from(change) {
            return Err(format!("inconsistent endpoint sign at lane {i}").into());
        }
        let event = &events[4 * i..4 * i + 4];
        peak = peak.max(check_root(x, y, h, event)?);
    }
    Ok(peak)
}

fn window(driver: &CudaDriver, module: CUmodule, a: &[f32], b: &[f32], h: f32) -> Result<Window> {
    let mut pool = Pool::new(driver, LANES);
    let input = upload(&mut pool, &[a, b].concat())?;
    let duration = upload(&mut pool, &[h])?;
    let status1 = pool.rows(4)?;
    let status2 = pool.rows(4)?;
    let out1 = pool.rows(16)?;
    let out2 = pool.rows(16)?;
    let status3 = pool.rows(4)?;
    let out3 = pool.rows(20)?;
    let times = measure(
        driver,
        &[
            graph(
                driver,
                module,
                "floor_sampled",
                &[input, duration, out1, status1],
                LANES,
            )?,
            graph(
                driver,
                module,
                "floor_crossings",
                &[input, duration, out2, status2],
                LANES,
            )?,
            graph(
                driver,
                module,
                "floor_screened",
                &[input, duration, out3, status3],
                LANES,
            )?,
        ],
    )?;
    status(driver, status3, LANES)?;
    status(driver, status1, LANES)?;
    status(driver, status2, LANES)?;
    let mut sampled = vec![f32::NAN; 4 * LANES];
    let mut localized = sampled.clone();
    driver.copy_d2h(&mut sampled, out1)?;
    driver.copy_d2h(&mut localized, out2)?;
    if !sampled.iter().chain(&localized).all(|x| x.is_finite()) {
        return Err("non-finite floor event".into());
    }
    let mut screened = vec![f32::NAN; 5 * LANES];
    driver.copy_d2h(&mut screened, out3)?;
    let mut skipped = 0;
    for (i, (p, q)) in localized
        .as_chunks::<4>()
        .0
        .iter()
        .zip(screened.as_chunks::<5>().0.iter())
        .enumerate()
    {
        if !p.iter().zip(q).all(|(a, b)| a.to_bits() == b.to_bits()) || !matches!(q[4], 0.0 | 1.0) {
            return Err(format!("screening disagrees at {i}: {p:?} / {q:?}").into());
        }
        skipped += usize::from(q[4] > 0.);
    }
    let max_residual = validate_events(a, b, h, &localized, &sampled)?;
    Ok(Window {
        max_residual,
        sampled,
        localized,
        times,
        skipped,
    })
}

impl Window {
    fn report(&self, tick: usize) -> Result<()> {
        let mut counts = [0usize; 4];
        for (p, q) in self
            .sampled
            .as_chunks::<4>()
            .0
            .iter()
            .zip(self.localized.as_chunks::<4>().0.iter())
        {
            if p[1] > 0. && q[1] == 0. {
                return Err(format!("missed sign change at tick {tick}: {p:?} -> {q:?}").into());
            }
            counts[0] += usize::from(p[1] > 0.);
            counts[1] += usize::from(q[1] > 0.);
            counts[2] += usize::from(q[3] > 0.);
            counts[3] += usize::from(q[3] > 0. && p[1] == 0.);
        }
        println!(
            "floor tick={tick} lanes={LANES} sampled={} located={} regular={} same_sign={} sampled_ns={} localized_ns={} screened_ns={} skipped={} max_residual_m={:e}",
            counts[0],
            counts[1],
            counts[2],
            counts[3],
            self.times[0],
            self.times[1],
            self.times[2],
            self.skipped,
            self.max_residual
        );
        Ok(())
    }
}

pub(super) fn run(
    driver: &CudaDriver,
    path: &Path,
    data: &Capture,
    states: &[Vec<f32>; TICKS],
) -> Result<()> {
    let module = driver.load_cubin(path)?;
    let points = endpoints(driver, module, data, states, 129)?;
    let (rows, _) = points.as_chunks::<{ 2 * LANES }>();
    let long = window(driver, module, &rows[0], &rows[4], 0.020)?;
    long.report(0)?;
    let mut short = Vec::new();
    for tick in 1..=TICKS {
        let w = window(driver, module, &rows[tick - 1], &rows[tick], 0.005)?;
        w.report(tick)?;
        short.push(w);
    }
    let mut counts = [0usize; 4];
    let mut missing = [false; N];
    let mut extra = [false; N];
    for i in 0..LANES {
        let hit = short.iter().any(|w| w.sampled[4 * i + 1] > 0.);
        let candidate = long.localized[4 * i + 1] > 0.;
        missing[i / POINTS] |= hit && !candidate;
        extra[i / POINTS] |= !hit && candidate;
        counts[usize::from(hit) * 2 + usize::from(candidate)] += 1;
    }
    println!(
        "20ms vs 4x5ms endpoint guards: neither={} long_only={} short_only={} both={}",
        counts[0], counts[1], counts[2], counts[3]
    );
    println!(
        "intervals with mismatched endpoint guards: short_only={} long_only={} of {N}",
        missing.iter().filter(|&&b| b).count(),
        extra.iter().filter(|&&b| b).count(),
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn check_cubic_guard_including_hidden_crossings() {
        // Both ends above the floor with g(t) = (t-1/4)(t-3/4).
        let a = [0.1875, -1.0];
        let b = [0.1875, 1.0];
        assert_eq!(
            check_root(&a, &b, 1.0, &[0.25, 1.0, -0.5, 1.0]).unwrap(),
            0.0
        );
        assert!(check_root(&a, &b, 1.0, &[0.5, 1.0, -0.5, 1.0]).is_err());
        assert!(check_root(&a, &b, 1.0, &[0.25, 0.0, -0.5, 1.0]).is_err());
        assert!(check_root(&a, &b, 1.0, &[0.25, 1.0, 0.0, 1.0]).is_err());
    }
}
