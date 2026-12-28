// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
//! Sensitivity of a vertical lift across floor, finger contact and liftoff.

use super::Result;
use rumoca_exec_cuda::{CUmodule, CUstream, CudaDriver, DeviceReal};
use std::{f64::consts::PI, ffi::c_void, ptr};

const TICKS: usize = 2000;
const DT: f64 = 0.0005;
const STATE: usize = 18;
const HEIGHT: f64 = 0.12;
const MASS: f64 = 10.;
const DH: f64 = 0.00002;
const DM: f64 = 0.01;
const CASES: [(f64, f64); 5] = [
    (HEIGHT, MASS),
    (HEIGHT + DH, MASS),
    (HEIGHT - DH, MASS),
    (HEIGHT, MASS + DM),
    (HEIGHT, MASS - DM),
];

fn motion(k: usize) -> [f64; 2] {
    let t = k as f64 * DT;
    let phase = PI * ((t - 0.1) / 0.6).clamp(0., 1.);
    [(1. - phase.cos()) * 0.5, PI / 1.2 * phase.sin()]
}

fn drive() -> Vec<f64> {
    let mut data = Vec::with_capacity(6 * CASES.len() * TICKS);
    for (height, mass) in CASES {
        for k in 0..TICKS {
            let [p, v] = motion(k);
            data.extend([height * p, height * v, mass, 0.021, 0.007, DT]);
        }
    }
    data
}

fn run<T: DeviceReal + Default>(d: &CudaDriver, module: CUmodule, drives: &[T]) -> Result<Vec<T>> {
    let mut result = vec![T::default(); STATE * CASES.len() * TICKS];
    let f = d.get_function(module, "lift_trace")?;
    let mut input = d.alloc::<T>(drives.len())?;
    let mut buffer = d.alloc::<T>(result.len())?;
    let mut rows = CASES.len() as u32;
    let mut n = TICKS as u32;
    d.copy_h2d(input, drives)?;
    let mut args: [*mut c_void; 4] = [
        ptr::from_mut(&mut input).cast(),
        ptr::from_mut(&mut buffer).cast(),
        ptr::from_mut(&mut rows).cast(),
        ptr::from_mut(&mut n).cast(),
    ];
    // SAFETY: each lane owns TICKS rows of six drive values and 18 recorded outputs.
    // All input and output allocations remain live through synchronization.
    unsafe {
        d.enqueue_kernel(
            f,
            [1, 1, 1],
            [32, 1, 1],
            CUstream::null(),
            &mut args,
            "lift trace",
        )?
    };
    d.synchronize()?;
    d.copy_d2h(&mut result, buffer)?;
    d.free(input)?;
    d.free(buffer)?;
    Ok(result)
}

fn pullback<T: Copy + Into<f64>>(trace: &[T], tick: usize, component: usize) -> [f64; 2] {
    let mut bars = [0.; 3];
    bars[component] = 1.;
    let mut result = [0.; 2];
    for k in (0..tick).rev() {
        let jac = &trace[k * STATE + 3..(k + 1) * STATE];
        let column = |i: usize| (0..3).map(|j| bars[j] * jac[5 * j + i].into()).sum::<f64>();
        let [p, v] = motion(k);
        result[0] += column(2) * p + column(3) * v;
        result[1] += column(4);
        bars = [column(0), column(1), 0.];
    }
    result
}

pub(super) fn check(d: &CudaDriver, wide: CUmodule, narrow: CUmodule) -> Result<bool> {
    let data = drive();
    let trace = run(d, wide, &data)?;
    let narrow = run(
        d,
        narrow,
        &data.iter().map(|v| *v as f32).collect::<Vec<_>>(),
    )?;
    let mut ok = trace.iter().all(|v| v.is_finite()) && narrow.iter().all(|v| v.is_finite());
    for (tick, component) in [(800, 0), (2000, 0), (2000, 2)] {
        let observed = |i: usize| trace[(i * TICKS + tick - 1) * STATE + component];
        let fd = [
            (observed(1) - observed(2)) / (2. * DH),
            (observed(3) - observed(4)) / (2. * DM),
        ];
        let ad = pullback(&trace, tick, component);
        let small = pullback(&narrow, tick, component);
        println!(
            "lift at {:.3}s {}={:.9} d/d[amplitude,mass] FD={fd:.8?} AD64={ad:.8?} AD32={small:.8?}",
            tick as f64 * DT,
            if component == 0 { "height" } else { "force" },
            observed(0)
        );
        for j in 0..2 {
            ok &= (ad[j] - fd[j]).abs() < 1e-4 && (small[j] - fd[j]).abs() < 0.003;
        }
    }
    let last = &trace[(TICKS - 1) * STATE..];
    Ok(ok && (last[0] - 0.10591216).abs() < 0.00002 && (last[2] - 98.0665).abs() < 0.01)
}
