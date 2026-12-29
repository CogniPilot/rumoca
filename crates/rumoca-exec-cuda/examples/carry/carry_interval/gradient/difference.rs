// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Probe the complete saved transition. Compare the accepted pairs, slots,
//! active rows and joint limits before looking at either slope.
mod branches;

use self::branches::{Change, Predicates};
use super::{Capture, DIFF, N, Result, SAMPLE, SCENE, check_status, checkpoint, inputs};
use crate::{
    carry::CONTACTS,
    g1_plant::{Interval, Launch, Rule},
};
use rumoca_exec_cuda::{CUmodule, CUstream, CudaDriver};
use std::{collections::BTreeMap, ops::Range};

const STATE: usize = SCENE.state();
const ACTIVE: usize = SCENE.velocity() * (SCENE.velocity() + 1) + SCENE.output() + 1;
const TAGS: usize = 2 + CONTACTS;
const COUNTERS: usize = ACTIVE - 1 - SCENE.velocity() - 4;

struct Trial {
    input: Vec<f32>,
    output: Vec<f32>,
    active: Vec<Predicates>,
}

fn sample_index(column: usize) -> usize {
    if column < STATE {
        column
    } else {
        column + SCENE.velocity()
    }
}

fn normalize(q: &mut [f32]) {
    let norm = q.iter().map(|&v| f64::from(v).powi(2)).sum::<f64>().sqrt();
    for value in q {
        *value = (f64::from(*value) / norm) as f32;
    }
}

fn perturb(initial: &[f32], columns: Range<usize>, step: f32) -> Vec<f32> {
    let mut x = initial.to_vec();
    for (i, row) in x.as_chunks_mut::<SAMPLE>().0.iter_mut().enumerate() {
        let col = columns.start + i % columns.len();
        row[sample_index(col)] += step;
        // Move on the unit sphere. Use the actual rounded chord below,
        // including the small changes in the other three components.
        for start in [3, 39] {
            if (start..start + 4).contains(&col) {
                normalize(&mut row[start..start + 4]);
            }
        }
    }
    x
}

fn slope(
    positive: &Trial,
    negative: &Trial,
    seed: &[f32],
    gradient: &[f32],
    i: usize,
    span: f32,
) -> (f64, f64) {
    let diff = |x: f32, y: f32| (f64::from(x) - f64::from(y)) / f64::from(span);
    let measured = (0..STATE)
        .map(|j| {
            let at = i * SCENE.output() + j;
            f64::from(seed[i * STATE + j]) * diff(positive.output[at], negative.output[at])
        })
        .sum();
    let predicted = (0..DIFF)
        .map(|j| {
            let at = i * SAMPLE + sample_index(j);
            f64::from(gradient[i * DIFF + j]) * diff(positive.input[at], negative.input[at])
        })
        .sum();
    (measured, predicted)
}

#[derive(Default)]
struct Slopes {
    scaled: Vec<f64>,
    squared_error: f64,
    magnitude: f64,
    worst: (f64, usize),
}

impl Slopes {
    fn add(&mut self, row: usize, (fd, ad): (f64, f64)) -> Result<()> {
        if !(fd.is_finite() && ad.is_finite()) {
            return Err(format!("nonfinite slope at row {row}").into());
        }
        let residual = (fd - ad).abs() / (1. + fd.abs().max(ad.abs()));
        if residual > self.worst.0 {
            self.worst = (residual, row);
        }
        self.scaled.push(residual);
        self.squared_error += (fd - ad).powi(2);
        self.magnitude += ad * ad;
        Ok(())
    }

    fn summary(&mut self) -> String {
        let n = self.scaled.len();
        if n == 0 {
            return "none".into();
        }
        self.scaled.sort_unstable_by(f64::total_cmp);
        format!(
            "n={n} scaled p50={:.3e} p90={:.3e} max={:.3e} at row {}",
            self.scaled[n / 2],
            self.scaled[9 * n / 10],
            self.worst.0,
            self.worst.1
        )
    }
}

#[derive(Default)]
struct Crossing {
    held: Slopes,
    changed: Slopes,
    gap: Slopes,
}

fn report(
    label: &str,
    base: &Trial,
    sides: [&Trial; 2],
    seed: &[f32],
    gradient: &[f32],
    h: f32,
) -> Result<()> {
    let [plus, minus] = sides;
    let mut fixed = Slopes::default();
    let mut crossings = BTreeMap::<Change, Crossing>::new();
    for i in 0..N {
        let pos = base.change(plus, i);
        let neg = base.change(minus, i);
        let kind = pos.max(neg);
        if kind == Change::Same {
            fixed.add(i, slope(plus, minus, seed, gradient, i, 2. * h))?;
            continue;
        }
        // A central slope across a switch is not a derivative of either
        // branch. Test each side against the nominal adjoint separately.
        let entry = crossings.entry(kind).or_default();
        let up = slope(plus, base, seed, gradient, i, h);
        let down = slope(base, minus, seed, gradient, i, h);
        entry.gap.add(i, (up.0, down.0))?;
        for (change, value) in [(pos, up), (neg, down)] {
            if change == Change::Same {
                entry.held.add(i, value)?;
            } else {
                entry.changed.add(i, value)?;
            }
        }
    }
    let n = fixed.scaled.len();
    if n == 0 || fixed.magnitude == 0. {
        return Err(format!("no active {label} derivative on fixed rows").into());
    }
    println!(
        "FD {label}, h={h:.3e}, stable={n}/{N}, changed={}, relative L2={:.3e}, {}",
        N - n,
        (fixed.squared_error / fixed.magnitude).sqrt(),
        fixed.summary()
    );
    for (kind, mut group) in crossings {
        println!(
            "  {kind:?}, side gap [{}], held [{}], crossed [{}]",
            group.gap.summary(),
            group.held.summary(),
            group.changed.summary()
        );
    }
    Ok(())
}

pub(super) fn verify(
    driver: &CudaDriver,
    module: CUmodule,
    data: &Capture,
    ticks: usize,
    gradient: &[f32],
) -> Result<()> {
    let mut physics = Interval::for_scene(driver, module, SCENE, N, ticks)?;
    let (saved, base, width) = checkpoint(&mut physics)?;
    let mut ops = Vec::new();
    physics.append_step(&mut ops, Rule::Exact, true, Some(saved))?;
    let mut devices = Vec::new();
    for frame in &physics.frames {
        let device = physics.pool.rows(3 * size_of::<u32>())?;
        ops.push(Launch::new(
            "drive_predicates",
            &[frame.x, device, saved.status],
        ));
        devices.push(device);
    }
    let graph = physics.capture(&ops)?;
    let mut modes = vec![0.0f32; 3 * N * ticks];
    let mut tape = vec![0.0f32; width * N * ticks];
    let mut trial = |input: Vec<f32>| -> Result<Trial> {
        driver.copy_h2d(saved.input, &input)?;
        // SAFETY: the captured checkpoint and all frames outlive this graph.
        unsafe { graph.enqueue(CUstream::null())? };
        driver.synchronize()?;
        check_status(driver, saved.status)?;
        let mut output = vec![f32::NAN; N * SCENE.output()];
        driver.copy_d2h(&mut output, saved.output)?;
        driver.copy_d2h(&mut tape, base)?;
        for (chunk, &device) in modes
            .as_chunks_mut::<{ 3 * N }>()
            .0
            .iter_mut()
            .zip(&devices)
        {
            driver.copy_d2h(chunk, device)?;
        }
        let active = tape
            .chunks_exact(width)
            .zip(modes.as_chunks::<3>().0)
            .map(|(record, drive)| Predicates {
                iterations: record[COUNTERS] as usize,
                contacts: record[COUNTERS + 1] as usize,
                tags: std::array::from_fn(|i| record[ACTIVE + i].to_bits()),
                drive: std::array::from_fn(|i| drive[i].to_bits()),
            })
            .collect();
        Ok(Trial {
            input,
            output,
            active,
        })
    };
    let (initial, seed) = inputs(data);
    let unperturbed = trial(initial.clone())?;
    for (label, columns, delta) in [
        ("robot pose", 0..36, 1. / 16384.),
        ("payload pose", 36..43, 1. / 16384.),
        ("robot velocity", 43..78, 1. / 128.),
        ("payload velocity", 78..84, 1. / 128.),
        ("command", 84..DIFF, 1. / 1024.),
    ] {
        for step in [delta, delta / 4.] {
            let plus = trial(perturb(&initial, columns.clone(), step))?;
            let minus = trial(perturb(&initial, columns.clone(), -step))?;
            report(label, &unperturbed, [&plus, &minus], &seed, gradient, step)?;
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn warm_start_and_physics_parameters_are_constant() {
        let inputs = vec![0.0; SAMPLE * 29];
        let step = 1. / 512.;
        let controls = perturb(&inputs, STATE..DIFF, step);
        for (i, row) in controls.as_chunks::<SAMPLE>().0.iter().enumerate() {
            assert_eq!(row[125 + i], step);
            assert_eq!(row.iter().filter(|&&x| x != 0.).count(), 1);
        }
    }

    #[test]
    fn orientation_perturbations_stay_on_the_unit_sphere() {
        let mut initial = [0.; SAMPLE];
        initial[39] = 1.;
        let x = perturb(&initial, 40..41, 0.125);
        assert!(x[39] < 1. && x[40] > 0.);
        assert!((x[39] * x[39] + x[40] * x[40] - 1.).abs() <= f32::EPSILON);
    }
}
