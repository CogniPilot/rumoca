// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Reuse the exact input, warm start, command and terminal seed from the replay gate.

use super::{Batch, INPUT, OUTPUT, Result, Rule, TICKS};
use crate::{g1_plant::Interval, g1_sensitivity::checkpoint};
use rumoca_exec_cuda::{CUmodule, CUstream, CudaDriver};

const WARMUP: usize = 4;
const SAMPLES: usize = 21;

pub(super) fn run(
    driver: &CudaDriver,
    module: CUmodule,
    initial: &[f32],
    seed: &[f32],
    expected: &Batch,
) -> Result<()> {
    let n = initial.len() / INPUT;
    let mut interval = Interval::new(driver, module, n, TICKS)?;
    let (saved, _, layout) = checkpoint(&mut interval)?;
    let words = layout.words();
    driver.copy_h2d(interval.frames[0].x, initial)?;
    driver.copy_h2d(interval.seed, seed)?;
    let mut ops = Vec::new();
    interval.append_step(&mut ops, Rule::Exact, true, None)?;
    let forward = interval.capture(&ops)?;
    ops.clear();
    interval.append_step(&mut ops, Rule::Exact, true, Some(saved))?;
    interval.append_pullback(&mut ops, Rule::Exact, Some(saved))?;
    let combined = interval.capture(&ops)?;
    let graphs = [&forward, &combined];
    let mut timer = driver.graph_timer()?;
    let mut samples = [[0u128; SAMPLES]; 2];
    for round in 0..WARMUP + SAMPLES {
        for index in [round % 2, 1 - round % 2] {
            let check = round == 0 || round == WARMUP + SAMPLES - 1;
            if check {
                poison(driver, &interval, n, index == 1)?;
            }
            // SAFETY: The interval owns every captured buffer. The timer waits for the
            // final event on the default stream before we reuse any of these buffers.
            let elapsed = unsafe { timer.measure(graphs[index], CUstream::null())? };
            if check {
                compare(&Batch::read(driver, &interval, n)?, expected, index == 1)?;
            }
            if round >= WARMUP {
                samples[index][round - WARMUP] = elapsed.as_nanos();
            }
        }
    }
    for (stage, mut times) in ["forward", "record+pullback"].into_iter().zip(samples) {
        let raw = times;
        times.sort_unstable();
        println!(
            "interval {stage} worlds={n} ticks={TICKS} record_words_per_tick={words} median_ns={} samples_ns={raw:?}",
            times[SAMPLES / 2]
        );
    }
    Ok(())
}

fn compare(actual: &Batch, expected: &Batch, reverse: bool) -> Result<()> {
    Batch::same_bits(&actual.next, &expected.next)?;
    if reverse {
        Batch::same_bits(&actual.gradient, &expected.gradient)?;
    }
    Ok(())
}

fn poison(driver: &CudaDriver, interval: &Interval<'_>, n: usize, reverse: bool) -> Result<()> {
    driver.copy_bytes_h2d(interval.status, &vec![255; n * 4])?;
    let empty = vec![f32::NAN; n * OUTPUT];
    for frame in &interval.frames {
        driver.copy_h2d(frame.z, &empty)?;
    }
    let fill = if reverse { f32::NAN } else { 0. };
    driver.copy_h2d(interval.frames[0].gradient, &vec![fill; n * super::DIFF])?;
    Ok(())
}
