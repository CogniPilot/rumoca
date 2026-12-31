// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Isolated device timings for the generated gradient, outside training samples.

use super::{ACTIONS, Arg, FEATURES, PARAMETERS, Result, decisions};
use rumoca_exec_cuda::{
    CUdeviceptr, CUfunction, CUmodule, CUstream, CudaDriver, CudaGraph, CudaKernelStage,
};
use rumoca_phase_schedule::worksharing::grid::Partition;
use std::{sync::OnceLock, time::Duration};

const MAX_WORLDS: usize = 8192;
const REPEATS: usize = 8;
const TRIALS: usize = 9;
const WIDTHS: [u32; 3] = [128, 64, 32];
// Preserve alignment and guard the entire final padded block.
const PREFIX: usize = 32;
const WORDS: usize = PREFIX + PARAMETERS.next_multiple_of(128);
const UNWRITTEN: f64 = f64::MAX;

pub(super) fn partition(device: &CudaDriver, module: CUmodule) -> Result<Partition> {
    let name = "hosted_policy_gradient";
    crate::linear_launch::batch_partition(
        device,
        device.get_function(module, name)?,
        name,
        crate::worlds(),
        PARAMETERS.try_into()?,
        crate::resident_limits::config().gradient_threads,
    )
}

pub(super) fn if_requested(device: &CudaDriver, module: CUmodule) -> Result<()> {
    static PROFILE: OnceLock<std::result::Result<(), String>> = OnceLock::new();
    if !crate::resident_limits::config().calibrate_gradient {
        return Ok(());
    }
    PROFILE
        .get_or_init(|| {
            device
                .in_context(|| profile(device, module))
                .map_err(|e| e.to_string())
        })
        .clone()
        .map_err(Into::into)
}

struct Buffer<'d> {
    device: &'d CudaDriver,
    address: CUdeviceptr,
}

impl<'d> Buffer<'d> {
    fn upload(device: &'d CudaDriver, values: &[f64]) -> Result<Self> {
        let buffer = Self {
            device,
            address: device.alloc::<f64>(values.len())?,
        };
        device.copy_h2d(buffer.address, values)?;
        Ok(buffer)
    }

    fn input(device: &'d CudaDriver, width: usize, stride: usize) -> Result<Self> {
        let n = MAX_WORLDS * decisions() * width;
        let values: Vec<_> = (0..n)
            .map(|i| (((i * stride) % 251) as f64 - 125.0) / 137.0)
            .collect();
        Self::upload(device, &values)
    }
}

impl Drop for Buffer<'_> {
    fn drop(&mut self) {
        let _ = self.device.free(self.address);
    }
}

fn profile(device: &CudaDriver, module: CUmodule) -> Result<()> {
    // Reject the old fixed-batch module before launching a variable-width kernel.
    device.get_function(module, "hosted_policy_predict_worlds")?;
    let function = device.get_function(module, "hosted_policy_gradient")?;
    let slopes = Buffer::input(device, ACTIONS + 1, 17)?;
    let observations = Buffer::input(device, FEATURES, 29)?;
    let gradient = Buffer::upload(device, &[UNWRITTEN; WORDS])?;
    let mut timer = device.graph_timer()?;
    for worlds in [64, 256, 369, 512, 1024, 2048, 4096, 6144, MAX_WORLDS as u32] {
        let arguments = [
            Arg::Address(slopes.address),
            Arg::Address(observations.address),
            Arg::Address(gradient.address + (PREFIX * size_of::<f64>()) as u64),
            Arg::Unsigned(worlds),
        ];
        let graphs = WIDTHS
            .into_iter()
            .map(|threads| build_graph(device, function, &arguments, threads))
            .collect::<Result<Vec<_>>>()?;
        let mut expected = None;
        let mut measure = |index: usize| -> Result<Duration> {
            device.copy_h2d(gradient.address, &[UNWRITTEN; WORDS])?;
            let time = unsafe { timer.measure(&graphs[index], CUstream::null())? };
            let words = checked_gradient(&gradient)?;
            if expected.get_or_insert(words) != &words {
                let threads = WIDTHS[index];
                return Err(
                    format!("gradient mismatch for {worlds} worlds, {threads} threads").into(),
                );
            }
            Ok(time)
        };
        // Warm each graph and establish the bitwise reference at 128 threads.
        for index in 0..WIDTHS.len() {
            measure(index)?;
        }
        let mut samples = [[Duration::ZERO; WIDTHS.len()]; TRIALS];
        for (trial, row) in samples.iter_mut().enumerate() {
            for offset in 0..WIDTHS.len() {
                let index = (trial + offset) % WIDTHS.len();
                row[index] = measure(index)?;
            }
        }
        for (index, threads) in WIDTHS.into_iter().enumerate() {
            let mut times = samples.map(|row| row[index]);
            times.sort_unstable();
            let time = times[TRIALS / 2] / REPEATS as u32;
            println!("Gradient profile {worlds} {threads} {}", time.as_nanos());
        }
    }
    Ok(())
}

fn build_graph<'d>(
    device: &'d CudaDriver,
    function: CUfunction,
    arguments: &[Arg; 4],
    threads: u32,
) -> Result<CudaGraph<'d>> {
    let indices = std::array::from_fn::<_, REPEATS, _>(|i| i);
    let stages = indices.map(|i| CudaKernelStage {
        function,
        grid: [(PARAMETERS as u32).div_ceil(threads), 1, 1],
        block: [threads, 1, 1],
        shared_bytes: 0,
        arguments,
        predecessors: &indices[i.saturating_sub(1)..i],
    });
    // Each launch overwrites the same private gradient. The predecessor chain
    // serializes writes, and the timer waits before any readback or reuse.
    Ok(unsafe { device.build_kernel_graph(&stages)? })
}

fn checked_gradient(buffer: &Buffer<'_>) -> Result<[u64; PARAMETERS]> {
    let mut output = [0.0; WORDS];
    buffer.device.copy_d2h(&mut output, buffer.address)?;
    let (before, rest) = output.split_at(PREFIX);
    let (values, after) = rest.split_at(PARAMETERS);
    if before.iter().chain(after).any(|&v| v != UNWRITTEN) {
        return Err("gradient calibration wrote outside the output region".into());
    }
    if values.iter().any(|&v| !v.is_finite() || v == UNWRITTEN) {
        return Err("gradient calibration returned invalid or unwritten output".into());
    }
    Ok(std::array::from_fn(|i| values[i].to_bits()))
}
