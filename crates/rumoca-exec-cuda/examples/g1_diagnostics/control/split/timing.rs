// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Keep timing labels on the same inputs and bracket the two compilations
//! in both orders. Only the two intact graphs participate in these samples.

use super::{Args, CUstream, CudaDriver, FINAL, Result, StagePairBuffers, TICKS, upload, verify};
use rumoca_exec_cuda::CudaGraph;
use std::{fmt::Write, fs, path::Path, time::Duration};

pub(super) struct Timings {
    graph: String,
    control: Option<String>,
}

impl Timings {
    pub(super) fn write(&self, dir: &Path) -> Result<()> {
        fs::write(dir.join("graph.tsv"), &self.graph)?;
        if let Some(rows) = &self.control {
            fs::write(dir.join("graph-control.tsv"), rows)?;
        }
        Ok(())
    }
}

fn record(mut run: impl FnMut(bool) -> Result<Duration>, paired: bool) -> Result<Timings> {
    let mut graph = String::from("round\tns\n");
    let mut control = paired.then(|| String::from("round\tcontrol_first\tns\n"));
    // Give even one-world graphs time to raise the clock. Both graphs get
    // the same number of warmup launches, outside the retained rounds.
    let mut warm = Duration::ZERO;
    for round in 0..4096 {
        let mut elapsed = run(false)?;
        if paired {
            elapsed = elapsed.min(run(true)?);
        }
        warm += elapsed;
        if round >= 4 && warm >= Duration::from_millis(100) {
            break;
        }
    }
    if let Some(rows) = &mut control {
        for round in 1..=64 {
            let first = round % 2 == 1;
            let a = run(first)?;
            let b = run(!first)?;
            let (baseline, proposed) = if first { (a, b) } else { (b, a) };
            writeln!(
                rows,
                "{round}\t{}\t{}",
                u8::from(first),
                baseline.as_nanos()
            )?;
            writeln!(graph, "{round}\t{}", proposed.as_nanos())?;
        }
    } else {
        for round in 1..=63 {
            writeln!(graph, "{round}\t{}", run(false)?.as_nanos())?;
        }
    }
    Ok(Timings { graph, control })
}

/// # Safety
/// Both compiled deployments must implement the same step ABI on the
/// supplied device inputs. The candidate graph and its allocations must
/// remain live through the last synchronized event.
pub(super) unsafe fn measure(
    driver: &CudaDriver,
    args: &Args,
    candidate: &CudaGraph<'_>,
    buffers: &StagePairBuffers<'_>,
    trace: &[f32],
) -> Result<Timings> {
    let mut timer = driver.graph_timer()?;
    let stream = CUstream::null();
    let Some(pair) = args.control else {
        return record(|_| Ok(unsafe { timer.measure(candidate, stream)? }), false);
    };
    let n = args.worlds as usize;
    let invalid = vec![f32::NAN; n * FINAL];
    let states = (0..TICKS)
        .map(|_| upload(driver, &invalid))
        .collect::<Result<Vec<_>>>()?;
    let exchange = driver.alloc_bytes(pair.exchange_bytes(args.worlds, TICKS)?)?;
    let status = driver.alloc_bytes(n * 4)?;
    driver.copy_bytes_h2d(status, &vec![0xff; n * 4])?;
    let other = StagePairBuffers {
        inputs: buffers.inputs,
        states: &states,
        exchange,
        status,
    };
    // SAFETY: only the read-only input slots alias. Each graph has its own
    // exchange, statuses and one distinct output buffer per verified tick.
    let control = unsafe { pair.build(driver, args.worlds, &other)? };
    unsafe { timer.measure(&control, stream)? };
    verify(driver, &other, trace, n)?;
    let timings = record(
        |use_control| {
            let graph = if use_control { &control } else { candidate };
            Ok(unsafe { timer.measure(graph, stream)? })
        },
        true,
    )?;
    verify(driver, &other, trace, n)?;
    verify(driver, buffers, trace, n)?;
    drop(control);
    for ptr in states.into_iter().chain([exchange, status]) {
        driver.free(ptr)?;
    }
    Ok(timings)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn samples_are_balanced_and_keep_the_labels_in_order() {
        let mut order = Vec::new();
        let times = record(
            |control| {
                order.push(control);
                Ok(Duration::from_millis(if control { 20 } else { 30 }))
            },
            true,
        )
        .unwrap();
        let (warm, actual) = order.split_at(10);
        assert_eq!(warm, [false, true].repeat(5));
        assert_eq!(actual, [true, false, false, true].repeat(32));
        let control = times.control.unwrap();
        assert_eq!(control.lines().count(), 65);
        assert_eq!(times.graph.lines().count(), 65);
        for i in 1..=64 {
            assert_eq!(
                control.lines().nth(i).unwrap(),
                format!("{i}\t{}\t20000000", i % 2)
            );
            assert_eq!(
                times.graph.lines().nth(i).unwrap(),
                format!("{i}\t30000000")
            );
        }
    }

    #[test]
    fn unpaired_profile_never_runs_a_control() {
        let times = record(
            |control| {
                assert!(!control);
                Ok(Duration::from_millis(10))
            },
            false,
        )
        .unwrap();
        assert!(times.control.is_none());
        assert_eq!(times.graph.lines().count(), 64);
    }
}
