// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compare reachable SM residency limits on an unchanged compiled graph.

use super::{
    CUstream, CudaDriver, CudaStagePair, FINAL, Path, Result, StagePairBuffers, check_tick,
    integers,
};
use std::{fmt::Write, fs};

fn verify(
    driver: &CudaDriver,
    buffers: &StagePairBuffers<'_>,
    trace: &[f32],
    worlds: usize,
) -> Result<()> {
    if integers(driver, buffers.status, worlds)?
        .iter()
        .any(|&code| code != 0)
    {
        return Err("failed control step during residency sweep".into());
    }
    let mut state = vec![f32::NAN; worlds * FINAL];
    for (tick, &ptr) in buffers.states.iter().enumerate() {
        driver.copy_d2h(&mut state, ptr)?;
        check_tick(&state, trace, tick)?;
    }
    Ok(())
}

fn comparison(
    driver: &CudaDriver,
    pair: CudaStagePair,
    limits: &[u32],
) -> Result<Vec<([u32; 2], CudaStagePair)>> {
    let limits = limits.try_into().map_err(|_| "expected two block limits")?;
    let mut variants = vec![(pair.residency(driver)?, pair)];
    if let Some(candidate) = pair.with_residency_limits(driver, limits)? {
        let actual = candidate.residency(driver)?;
        if actual != variants[0].0 {
            variants.push((actual, candidate));
        }
    }
    Ok(variants)
}

/// # Safety
/// Caller must uphold the buffer and module lifetimes of CudaStagePair::build
/// until the last synchronous event. No other stream can use these buffers.
pub(super) unsafe fn sweep(
    driver: &CudaDriver,
    pair: CudaStagePair,
    worlds: u32,
    buffers: &StagePairBuffers<'_>,
    trace: &[f32],
    output: &Path,
    limits: Option<&[u32]>,
) -> Result<()> {
    let mut graphs = Vec::new();
    let mut timer = driver.graph_timer()?;
    let stream = CUstream::null();
    let (variants, file, rounds) = match limits {
        Some(bounds) => (comparison(driver, pair, bounds)?, "paired.tsv", 64),
        None => (pair.residency_variants(driver)?, "residency.tsv", 16),
    };
    let reference = pair.dynamic_shared_bytes(worlds);
    for (mut blocks, variant) in variants {
        let bytes = variant.dynamic_shared_bytes(worlds);
        if !graphs.is_empty() && bytes == reference {
            continue;
        }
        for i in 0..2 {
            if bytes[i] == reference[i] {
                blocks[i] = pair.residency(driver)?[i];
            }
        }
        // SAFETY: only the dynamic byte count differs between graph variants.
        let graph = unsafe { variant.build(driver, worlds, buffers)? };
        // SAFETY: completion of the measured graph precedes the trace check.
        unsafe { timer.measure(&graph, stream)? };
        verify(driver, buffers, trace, worlds as usize)?;
        graphs.push((blocks, bytes, graph));
    }

    let mut rows =
        String::from("producer_sm\tconsumer_sm\tproducer_bytes\tconsumer_bytes\tround\tns\n");
    // Visit all variants before resampling, reverse adjacent rounds, and
    // rotate the starting position for each pair of rounds.
    for round in 0..rounds {
        for offset in 0..graphs.len() {
            let step = if round % 2 == 0 {
                offset
            } else {
                graphs.len() - offset - 1
            };
            let ([a, b], [x, y], graph) = &graphs[(round / 2 + step) % graphs.len()];
            // SAFETY: all graphs and their argument allocations remain live
            // across these non-overlapping synchronous intervals.
            let time = unsafe { timer.measure(graph, stream)? };
            writeln!(rows, "{a}\t{b}\t{x}\t{y}\t{round}\t{}", time.as_nanos())?;
        }
    }
    verify(driver, buffers, trace, worlds as usize)?;
    fs::write(output.join(file), rows)?;
    Ok(())
}
