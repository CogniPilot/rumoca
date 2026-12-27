// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Exchange each tick on device and check its state before measuring the graph.

mod residency;

use super::super::super::{
    Args, CUstream, CudaDriver, Output, Result, STRIDE, TICKS, TRACE, integers, time, upload,
};
use super::{FINAL, exact};
use rumoca_exec_cuda::{CudaStagePair, StagePairBuffers};
use std::{fmt::Write as _, fs, path::Path, time::Duration};

fn check_tick(state: &[f32], trace: &[f32], tick: usize) -> Result<()> {
    if tick >= TICKS
        || state.is_empty()
        || !state.len().is_multiple_of(FINAL)
        || trace.len() != state.len() / FINAL * TRACE
    {
        return Err("incomplete split trace".into());
    }
    for (world, (actual, expected)) in state
        .as_chunks::<FINAL>()
        .0
        .iter()
        .zip(trace.as_chunks::<TRACE>().0.iter())
        .enumerate()
    {
        let start = tick * STRIDE;
        exact("split tick", actual, &expected[start..start + FINAL])
            .map_err(|e| format!("world {world} tick {tick}: {e}"))?;
    }
    Ok(())
}

/// Exclude the warm-up round and keep both the event samples and the
/// compiler's actual allocation. Neither enters the full-graph stopwatch.
fn write_samples(
    driver: &CudaDriver,
    pair: CudaStagePair,
    worlds: u32,
    samples: &[Vec<[Duration; 2]>],
    path: &Path,
) -> Result<()> {
    let (major, minor) = driver.compute_capability()?;
    let sms = driver.multiprocessor_count()?;
    let limits = driver.sm_limits()?;
    let mut rows = String::from(
        "stage\tworlds\tthreads\tworkers\tbuckets\trecord_bytes\tregisters\tshared_bytes\tlocal_bytes\tresident_blocks_per_sm\tround\ttick\tns\n",
    );
    for (stage, function) in pair.functions().into_iter().enumerate() {
        let used = driver.kernel_resources(function)?;
        let threads = pair.block_threads()[stage];
        let resident = pair.residency(driver)?[stage];
        let geometry = format!(
            "{stage}\t{worlds}\t{threads}\t{}\t{}\t{}\t{}\t{}\t{}\t{resident}",
            pair.workers_per_world()[stage],
            pair.bucket_count(),
            pair.record_bytes(),
            used.registers_per_thread,
            used.shared_bytes_per_block,
            used.local_bytes_per_thread
        );
        for (round, ticks) in samples.iter().enumerate().skip(1) {
            for (tick, pair) in ticks.iter().enumerate() {
                writeln!(
                    rows,
                    "{geometry}\t{round}\t{tick}\t{}",
                    pair[stage].as_nanos()
                )?;
            }
        }
    }
    fs::write(
        path.join("device.tsv"),
        format!(
            "major\tminor\tsms\twarp\tthreads\tblocks\tregisters\tshared_bytes\treserved_bytes\n{major}\t{minor}\t{sms}\t{}\t{}\t{}\t{}\t{}\t{}\n",
            limits.warp_size,
            limits.threads,
            limits.blocks,
            limits.registers,
            limits.shared_bytes,
            limits.reserved_bytes_per_block
        ),
    )?;
    let [a, b] = pair.dynamic_shared_bytes(worlds);
    fs::write(
        path.join("reservations.tsv"),
        format!("producer_bytes\tconsumer_bytes\n{a}\t{b}\n"),
    )?;
    fs::write(path.join("stages.tsv"), rows)?;
    Ok(())
}

pub(super) fn execute(
    driver: &CudaDriver,
    pair: CudaStagePair,
    args: &Args,
    name: &str,
    inputs: [Vec<f32>; 6],
    trace: &[f32],
) -> Result<Output> {
    let n = args.worlds as usize;
    let mut state = vec![f32::NAN; n * FINAL];
    let inputs = inputs
        .iter()
        .map(|values| upload(driver, values))
        .collect::<Result<Vec<_>>>()?;
    let states = (0..TICKS)
        .map(|_| upload(driver, &state))
        .collect::<Result<Vec<_>>>()?;
    let exchange = driver.alloc_bytes(pair.exchange_bytes(args.worlds, TICKS)?)?;
    let status = driver.alloc_bytes(n * 4)?;
    driver.copy_bytes_h2d(status, &vec![0xff; n * 4])?;
    let buffers = StagePairBuffers {
        inputs: &inputs,
        states: &states,
        exchange,
        status,
    };
    // SAFETY: this entry binds six validated G1 inputs, one private exchange and
    // distinct state buffers. The allocations live past the last synchronization.
    let graph = unsafe { pair.build(driver, args.worlds, &buffers)? };
    unsafe { graph.enqueue(CUstream::null())? };
    driver.synchronize()?;
    for (world, code) in integers(driver, status, n)?.into_iter().enumerate() {
        if code != 0 {
            return Err(format!("split G1 world {world} returned {code}").into());
        }
    }
    for (tick, &slot) in states.iter().enumerate() {
        driver.copy_d2h(&mut state, slot)?;
        check_tick(&state, trace, tick)?;
    }
    if args.profile_stages {
        // SAFETY: full replay and every tick above have completed. The two
        // measured entries use the very same arguments and state slots.
        // Record an intact replay independently of the split samples. Keep all
        // timings out of the external comparison, which uses a host stopwatch.
        let mut timer = driver.graph_timer()?;
        let mut whole = String::from("round\tns\n");
        // A one-world replay can finish dozens of times before the clock
        // ramps up. Give each fixture the same minimum warm-up duration.
        let mut warm = Duration::ZERO;
        for round in 0..4096 {
            warm += unsafe { timer.measure(&graph, CUstream::null())? };
            if round >= 4 && warm >= Duration::from_millis(100) {
                break;
            }
        }
        for round in 1..=63 {
            let elapsed = unsafe { timer.measure(&graph, CUstream::null())? };
            writeln!(whole, "{round}\t{}", elapsed.as_nanos())?;
        }
        let samples = unsafe { pair.profile(driver, args.worlds, &buffers, 6)? };
        for (round, record) in samples.iter().enumerate().skip(1) {
            for (tick, [producer, consumer]) in record.iter().enumerate() {
                println!(
                    "g1_stage_v1 case={name} worlds={n} round={round} tick={tick} producer_s={} consumer_s={}",
                    producer.as_secs_f64(),
                    consumer.as_secs_f64()
                );
            }
        }
        for (tick, &slot) in states.iter().enumerate() {
            driver.copy_d2h(&mut state, slot)?;
            check_tick(&state, trace, tick)?;
        }
        if let Some(dir) = &args.capture {
            write_samples(driver, pair, args.worlds, &samples, &dir.join(name))?;
            fs::write(dir.join(name).join("graph.tsv"), whole)?;
            if args.profile_residency || args.compare_residency.is_some() {
                // SAFETY: same verified ABI and allocations as the intact graph above.
                unsafe {
                    residency::sweep(
                        driver,
                        pair,
                        args.worlds,
                        &buffers,
                        trace,
                        &dir.join(name),
                        args.compare_residency.as_deref(),
                    )?;
                }
            }
        }
    }
    let elapsed = if args.check_only {
        None
    } else {
        let seconds = time(driver, &graph, name, n)?;
        for (tick, &slot) in states.iter().enumerate() {
            driver.copy_d2h(&mut state, slot)?;
            check_tick(&state, trace, tick)?;
        }
        Some(seconds)
    };
    let codes = integers(driver, status, n)?;
    if let Some(dir) = &args.capture {
        let bytes: Vec<_> = state.iter().flat_map(|x| x.to_le_bytes()).collect();
        fs::write(dir.join(name).join("control.bin"), bytes)?;
    }
    drop(graph);
    for ptr in inputs.into_iter().chain(states).chain([exchange, status]) {
        driver.free(ptr)?;
    }
    Ok((state, codes, elapsed))
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn must_check_intermediate_ticks_of_every_lane() {
        let mut state = vec![0.; 2 * FINAL];
        let mut trace = vec![0.; 2 * TRACE];
        trace[TRACE + STRIDE + FINAL - 1] = 1.;
        assert!(check_tick(&state, &trace, 1).is_err());
        state[2 * FINAL - 1] = 1.;
        check_tick(&state, &trace, 1).unwrap();
        assert!(check_tick(&state, &trace, TICKS - 1).is_err());
        assert!(check_tick(&state[..FINAL], &trace, 1).is_err());
    }
}
