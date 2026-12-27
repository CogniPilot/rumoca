// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
//! Check the tangent-space contact functions against generic reverse AD.
//! Motion seeds use a unit direction in each output, including the gap.
use super::{Result, run_twice};
use rumoca_exec_cuda::{CUmodule, CudaDriver};

const INPUT: usize = 35;
const OUTPUT: usize = 28;

// The free/free solution has a prescribed normal, held fixed while
// differentiating the separation. Endpoints use only the point difference.
fn common_normal(a: [f32; 8], b: [f32; 8]) -> [f32; 3] {
    let mut n = [0.; 3];
    let mut separation = 0.;
    for k in 0..3 {
        let (i, j) = ((k + 1) % 3, (k + 2) % 3);
        n[k] = a[3 + i] * b[3 + j] - a[3 + j] * b[3 + i];
        separation += (b[k] - a[k]) * n[k];
    }
    let length = n.iter().map(|x| x * x).sum::<f32>().sqrt();
    if length == 0.0 {
        return [1., 0., 0.];
    }
    n.map(|x| x * separation.signum() / length)
}

fn samples() -> Vec<f32> {
    let sphere = [0., 0., 0., 0., 0., 1., 0., 0.3];
    let shaft = [0., 0., 0.1, 0., 0., 1., 0.3, 0.25];
    let crossing = [0.08, 0.14, 0.17, 1., 0., 0., 0.2, 0.2];
    let inclined = [0.2, 0., 0.2, 0., 0.8, 0.6, 0.21, 0.25];
    let end = [0.23, 0.15, 0.5, 1., 0., 0., 0.1, 0.2];
    let ball = [0., 0.2, -0.1, 0., 1., 0., 0., 0.25];
    let mut points = Vec::new();
    for (a, b, slot, floor) in [
        (sphere, ball, 0., 1.),
        (sphere, shaft, 1., 1.),
        (sphere, inclined, 0., 1.),
        (sphere, inclined, 1., 1.),
        (sphere, ball, 0., 0.),
        (sphere, crossing, 0., 0.),
        (shaft, ball, 0., 0.),
        (sphere, end, 0., 0.),
        (shaft, crossing, 0., 0.),
        (shaft, inclined, 0., 0.),
        (shaft, end, 0., 0.),
        (end, shaft, 0., 0.),
    ] {
        for mode in [0., 1.] {
            for j in 0..13 {
                let mut seed = [0.; 13];
                seed[j] = 1.;
                points.extend(a);
                points.extend(b);
                points.extend(seed);
                points.extend([slot, floor, mode]);
                points.extend(common_normal(a, b));
            }
        }
    }
    points
}

fn compare(axis: &[f32], grad: &[f32], world: &[f32]) -> Result<f32> {
    let mut worst = 0f32;
    for k in 0..3 {
        let (i, j) = ((k + 1) % 3, (k + 2) % 3);
        let moment = axis[i] * grad[3 + j] - axis[j] * grad[3 + i];
        for (v, target) in [(world[k], grad[k]), (world[3 + k], moment)] {
            let error = (v - target).abs() / (1. + target.abs());
            if !error.is_finite() || error > 2e-5 {
                return Err(format!("axis {k}: {v} vs {target} from reverse AD").into());
            }
            worst = worst.max(error);
        }
    }
    Ok(worst)
}

pub(super) fn check(driver: &CudaDriver, module: CUmodule) -> Result<()> {
    let inputs = samples();
    let rows = inputs.len() / INPUT;
    let results = run_twice(
        driver,
        module,
        "rmc_witness_load",
        &inputs,
        rows,
        rows * OUTPUT,
    )?;
    let mut worst = 0f32;
    for (i, (x, out)) in inputs
        .as_chunks::<INPUT>()
        .0
        .iter()
        .zip(results.as_chunks::<OUTPUT>().0)
        .enumerate()
    {
        for body in 0..2 {
            let start = 8 * body;
            let d = compare(
                &x[start + 3..start + 6],
                &out[start..start + 8],
                &out[16 + body * 6..],
            )
            .map_err(|e| {
                format!(
                    "contact {} mode {} seed {} body {body}: {e}",
                    i / 26,
                    (i / 13) % 2,
                    i % 13
                )
            })?;
            worst = worst.max(d);
        }
    }
    println!("contact tangent rows={rows} max_scaled={worst:.6e}");
    Ok(())
}
