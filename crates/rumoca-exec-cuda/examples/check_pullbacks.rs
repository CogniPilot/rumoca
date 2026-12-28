// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Exercise generated pullbacks on the device. Perturb every coordinate of
//! the input separately, compare with a seeded central difference, and
//! require bitwise primal replay even for each perturbed row.

#![allow(unsafe_code)]

use rumoca_exec_cuda::{
    CUmodule, CUstream, CudaDriver, CudaKernelArgument as Arg, CudaKernelStage,
};
use std::{env, error::Error, path::Path};

mod contact_check;
mod pullback_probe;

type Result<T> = std::result::Result<T, Box<dyn Error>>;
const CALIBRATION_SEED: u32 = 7919;
const POINTS: usize = 13;
const H: f32 = 1. / 256.;
const BLOCK: u32 = 64;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct Layout {
    x: usize,
    y: usize,
}

impl Layout {
    fn of(device: &CudaDriver, module: CUmodule, name: &str) -> Result<Self> {
        let (p, bytes) = device.module_global(module, &format!("{name}_layout"))?;
        let mut raw = [0; 8];
        if bytes != raw.len() {
            return Err("unexpected pullback interface".into());
        }
        device.copy_bytes_d2h(&mut raw, p)?;
        let width = |v: &[u8]| -> Result<usize> {
            let n = u32::from_le_bytes(v.try_into()?) as usize;
            if !(1..=256).contains(&n) {
                return Err("outside the small tensor check domain".into());
            }
            Ok(n)
        };
        Ok(Self {
            x: width(&raw[..4])?,
            y: width(&raw[4..])?,
        })
    }

    fn points(self, name: &str, mut state: u32, count: usize) -> impl Iterator<Item = Vec<f32>> {
        // Dyadic steps and smooth operands away from reciprocal poles.

        let mut next = move || {
            state = state.wrapping_mul(1664525).wrapping_add(1013904223);
            (state >> 21) as f32 / 2048.
        };
        (0..count).map(move |row| {
            let mut point: Vec<_> = (0..self.x).map(|_| 0.25 + 0.5 * next()).collect();
            prepare_point(name, row, &mut point);
            point.extend((0..self.y).map(|_| next() * 2. - 1.));
            point
        })
    }

    fn samples(self, name: &str, seed: u32) -> Vec<f32> {
        let mut rows = vec![];
        for mut point in self.points(name, seed, POINTS) {
            rows.extend_from_slice(&point);
            for j in 0..self.x {
                point[j] += H;
                rows.extend_from_slice(&point);
                point[j] -= 2. * H;
                rows.extend_from_slice(&point);
                point[j] += H;
            }
        }
        rows
    }

    fn verify(self, inputs: &[f32], results: &[f32]) -> Result<f64> {
        let (x, y) = (self.x, self.y);
        let width = x + 2 * y;
        let rows = 1 + 2 * x;
        if results.len() != POINTS * rows * width || inputs.len() != POINTS * rows * (x + y) {
            return Err("incomplete pullback samples".into());
        }
        let row = |i: usize| &results[i * width..(i + 1) * width];
        for (i, r) in results.chunks_exact(width).enumerate() {
            if !r.iter().all(|v| v.is_finite())
                || !r[..y]
                    .iter()
                    .zip(&r[y..2 * y])
                    .all(|(a, b)| a.to_bits() == b.to_bits())
            {
                return Err(format!("invalid primal replay or derivative at row {i}").into());
            }
        }
        let mut worst = 0.0_f64;
        for sample in 0..POINTS {
            let i = sample * rows;
            let k = i * (x + y) + x;
            let seed = &inputs[k..k + y];
            for j in 0..x {
                worst = worst.max(coordinate_error(sample, j, seed, |offset| row(i + offset))?);
            }
        }
        Ok(worst)
    }
}

fn prepare_point(name: &str, row: usize, point: &mut [f32]) {
    if name == "WORK" {
        // The tangent-space identity assumes unit body and inertia orientations.
        for start in [3, 34 + 7] {
            let q = &mut point[start..start + 4];
            let norm = q.iter().map(|v| v * v).sum::<f32>().sqrt();
            q.iter_mut().for_each(|v| *v /= norm);
        }
    }
    if name == "TURN" {
        // Rest, a nonzero small-angle update, then ordinary spins.
        if row == 0 {
            point[4..7].fill(0.);
        }
        if row == 1 {
            point[7] = 0.005;
        }
    }
}

fn coordinate_error<'a>(
    sample: usize,
    j: usize,
    seed: &[f32],
    row: impl Fn(usize) -> &'a [f32],
) -> Result<f64> {
    let y = seed.len();
    let (plus, minus) = (row(1 + 2 * j), row(2 + 2 * j));
    let slope = seed
        .iter()
        .enumerate()
        .map(|(t, s)| f64::from(*s) * (f64::from(plus[t]) - f64::from(minus[t])))
        .sum::<f64>()
        / (2. * f64::from(H));
    let bar = f64::from(row(0)[2 * y + j]);
    let error = (slope - bar).abs() / (1. + slope.abs());
    if error > 0.001 {
        return Err(format!(
            "sample {sample} coordinate {j} reverse {bar} central {slope}, scaled error {error}"
        )
        .into());
    }
    Ok(error)
}

fn run_twice(
    driver: &CudaDriver,
    module: CUmodule,
    entry: &str,
    data: &[f32],
    rows: usize,
    count: usize,
) -> Result<Vec<f32>> {
    let input = driver.alloc::<f32>(data.len())?;
    let output = driver.alloc::<f32>(count)?;
    let flags = driver.alloc_bytes(4 * rows)?;
    driver.copy_h2d(input, data)?;
    let n = u32::try_from(rows)?;
    let call = CudaKernelStage {
        function: driver.get_function(module, entry)?,
        grid: [n.div_ceil(BLOCK), 1, 1],
        block: [BLOCK, 1, 1],
        shared_bytes: 0,
        arguments: &[
            Arg::Address(input),
            Arg::Address(output),
            Arg::Address(flags),
            Arg::Unsigned(n),
        ],
        predecessors: &[],
    };
    let mut previous: Vec<f32> = Vec::new();
    // SAFETY: widths are bound to the named kernel in the same trusted module.
    // The checked batch leaves all three buffers live on both replays.
    let graph = unsafe { driver.build_kernel_graph(&[call])? };
    for _ in 0..2 {
        let mut results = vec![f32::NAN; count];
        let mut status = vec![255; 4 * rows];
        driver.copy_bytes_h2d(flags, &status)?;
        driver.copy_h2d(output, &results)?;
        // SAFETY: same launch and stream, with a synchronous read before reuse.
        unsafe { graph.enqueue(CUstream::null())? };
        driver.copy_bytes_d2h(&mut status, flags)?;
        driver.copy_d2h(&mut results, output)?;
        if status.iter().any(|byte| *byte != 0) {
            return Err("invalid status or unwritten row".into());
        }
        if previous
            .iter()
            .zip(&results)
            .any(|(a, b)| a.to_bits() != b.to_bits())
        {
            return Err("replay changed result bits".into());
        }
        previous = results;
    }
    drop(graph);
    for addr in [input, output, flags] {
        driver.free(addr)?;
    }
    Ok(previous)
}

fn check(driver: &CudaDriver, module: CUmodule, name: &str, seed: u32) -> Result<()> {
    let entry = format!("rmc_vjp_{name}");
    let dims = Layout::of(driver, module, &entry)?;
    let data = dims.samples(name, seed);
    let rows = data.len() / (dims.x + dims.y);
    let results = run_twice(
        driver,
        module,
        &entry,
        &data,
        rows,
        rows * (dims.x + 2 * dims.y),
    )?;
    let worst = dims.verify(&data, &results)?;
    println!(
        "operator={name} gradients={} rows={rows} max_scaled={worst:.6e}",
        POINTS * dims.x
    );
    Ok(())
}

fn main() -> Result<()> {
    let mut args = env::args().skip(1);
    let path = args.next().ok_or("missing cubin")?;
    if path == "--identify" || path == "--validate" {
        return pullback_probe::run(args, path == "--validate");
    }
    let names: Vec<_> = args.collect();
    if names.is_empty() {
        return Err("expected operator names".into());
    }
    let driver = CudaDriver::new()?;
    driver.in_context(|| {
        let module = driver.load_cubin(Path::new(&path))?;
        for name in names {
            check(&driver, module, &name, CALIBRATION_SEED)
                .map_err(|e| format!("{name} failed: {e}"))?;
        }
        contact_check::check(&driver, module)
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn seeded_linear_check_rejects_wrong_direction_or_nonfinite_and_truncated_replay() {
        let layout = Layout { x: 2, y: 2 };
        let inputs = layout.samples("LINEAR", CALIBRATION_SEED);
        let mut rows = Vec::new();
        for p in inputs.as_chunks::<4>().0 {
            let (a, b) = (p[0] + 2. * p[1], -p[1]);
            rows.extend([a, b, a, b, p[2], 2. * p[2] - p[3]]);
        }
        assert!(layout.verify(&inputs, &rows).unwrap() < 1e-6);
        assert!(layout.verify(&inputs, &rows[6..]).is_err());
        rows[4] += 1.;
        assert!(layout.verify(&inputs, &rows).is_err());
        rows[4] = inputs[2];
        rows[0] = 0.;
        rows[2] = -0.;
        assert!(layout.verify(&inputs, &rows).is_err());
        rows[2] = 0.;
        assert!(layout.verify(&inputs, &rows).is_ok());
        rows[10] = f32::NAN;
        assert!(layout.verify(&inputs, &rows).is_err());
    }
}
