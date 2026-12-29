// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Same input, state seed and held command on both sides of the adjoint check.
mod difference;

use super::{Capture, ErrorNorm, N, Path, Result, field, forward::check_status};
use crate::{
    carry::INPUT,
    g1_plant::{
        Interval, Rule, Scene,
        checkpoint::{Checkpoint, ReverseLaunch},
    },
};
use rumoca_exec_cuda::{CUdeviceptr, CUmodule, CUstream, CudaDriver};

const SCENE: Scene = Scene::new(true);
const DIFF: usize = SCENE.gradient();
const SAMPLE: usize = SCENE.input();
const WARM_END: usize = SCENE.state() + SCENE.velocity();

fn inputs(data: &Capture) -> (Vec<f32>, Vec<f32>) {
    let mut initial = Vec::with_capacity(N * SAMPLE);
    let mut seed = Vec::with_capacity(N * SCENE.state());
    for row in data.inputs.as_chunks::<INPUT>().0 {
        let (x, bar) = row.split_at(SAMPLE - 4);
        initial.extend_from_slice(x);
        initial.extend_from_slice(&[1., 0., 0., 0.]);
        seed.extend_from_slice(bar);
    }
    (initial, seed)
}

fn checkpoint(physics: &mut Interval<'_>) -> Result<(Checkpoint, CUdeviceptr, usize)> {
    let words = physics.bind_variable_checkpoint(ReverseLaunch::default())?;
    let ticks = physics.frames.len();
    let bytes = ticks.checked_mul(4 * words).ok_or("record overflow")?;
    let base = physics.pool.rows(bytes)?;
    let slot = physics.pool.bytes(size_of_val(&base))?;
    physics
        .pool
        .driver()
        .copy_bytes_h2d(slot, &base.to_le_bytes())?;
    Ok((
        Checkpoint {
            slot,
            input: physics.frames[0].x,
            output: physics.frames[ticks - 1].z,
            observation: None,
            status: physics.status,
        },
        base,
        words,
    ))
}

fn run(
    driver: &CudaDriver,
    module: CUmodule,
    ticks: usize,
    data: &Capture,
    expected: &[f32],
    record: bool,
) -> Result<Vec<f32>> {
    let mut physics = Interval::for_scene(driver, module, SCENE, N, ticks)?;
    let saved = record
        .then(|| checkpoint(&mut physics))
        .transpose()?
        .map(|x| x.0);
    let (initial, seed) = inputs(data);
    driver.copy_h2d(physics.frames[0].x, &initial)?;
    driver.copy_h2d(physics.seed, &seed)?;
    driver.copy_bytes_h2d(physics.status, &vec![0xff; N * 4])?;
    let mut ops = Vec::new();
    physics.append_step(&mut ops, Rule::Exact, true, saved)?;
    physics.append_pullback(&mut ops, Rule::Exact, saved)?;
    let graph = physics.capture(&ops)?;
    // SAFETY: all captured pointers are owned by physics through synchronization.
    unsafe { graph.enqueue(CUstream::null())? };
    driver.synchronize()?;
    check_status(driver, physics.status)?;
    let mut output = vec![f32::NAN; N * SCENE.output()];
    driver.copy_d2h(&mut output, physics.frames[ticks - 1].z)?;
    for (row, (x, y)) in expected
        .chunks_exact(WARM_END + 4 * ticks + DIFF)
        .zip(output.as_chunks::<{ SCENE.output() }>().0)
        .enumerate()
    {
        if let Some(j) = x[..WARM_END]
            .iter()
            .zip(y)
            .position(|(a, b)| a.to_bits() != b.to_bits())
        {
            return Err(format!(
                "sensitivity forward mismatch [{row},{j}]: {} vs {}",
                x[j], y[j]
            )
            .into());
        }
    }
    let mut result = vec![f32::NAN; N * DIFF];
    driver.copy_d2h(&mut result, physics.frames[0].gradient)?;
    if let Some(i) = result.iter().position(|x| !x.is_finite()) {
        return Err(format!("non-finite pullback [{},{}]", i / DIFF, i % DIFF).into());
    }
    Ok(result)
}

fn compare(expected: &[f32], result: &[f32], ticks: usize) -> usize {
    let start = WARM_END + 4 * ticks;
    let mut changed = 0;
    println!("G1 carry state/action pullback, {ticks} tick(s)");
    for (label, range) in [
        ("robot dq", 0..36),
        ("box dq", 36..43),
        ("robot dv", 43..78),
        ("box dv", 78..84),
        ("du", 84..DIFF),
    ] {
        let mut norm = ErrorNorm::default();
        for (i, (x, y)) in expected
            .chunks_exact(start + DIFF)
            .zip(result.as_chunks::<DIFF>().0)
            .enumerate()
        {
            norm.add(
                i,
                &x[start + range.start..start + range.end],
                &y[range.clone()],
            );
        }
        changed += norm.changed;
        norm.report(label);
        if norm.changed != 0 {
            let j = range.start + norm.column;
            println!(
                "reference {:.8e}, native {:.8e}",
                expected[norm.row * (start + DIFF) + start + j],
                result[norm.row * DIFF + j]
            );
        }
    }
    changed
}

pub(in super::super) fn verify(
    driver: &CudaDriver,
    module: CUmodule,
    data: &Capture,
    dir: &Path,
    finite_difference: bool,
) -> Result<()> {
    let four = field(dir, "step4", N * 254)?;
    let mut changed = 0;
    for (ticks, expected) in [(1, &data.one), (4, &four)] {
        let result = run(driver, module, ticks, data, expected, false)?;
        let saved = run(driver, module, ticks, data, expected, true)?;
        if let Some(i) = saved
            .iter()
            .zip(&result)
            .position(|(a, b)| a.to_bits() != b.to_bits())
        {
            return Err(format!(
                "checkpoint mismatch after {ticks} ticks at [{},{}]: {} versus {}",
                i / DIFF,
                i % DIFF,
                result[i],
                saved[i]
            )
            .into());
        }
        println!("Full and checkpointed pullbacks match exactly after {ticks} tick(s)");
        changed += compare(expected, &result, ticks);
        if finite_difference {
            difference::verify(driver, module, data, ticks, &result)?;
        }
    }
    if changed != 0 {
        return Err("carry pullback differs".into());
    }
    Ok(())
}
