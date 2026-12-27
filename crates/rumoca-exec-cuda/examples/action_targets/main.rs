// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Resident action-target replay. Validate the whole window before timing.

#![allow(unsafe_code)]

use rumoca_exec_cuda::{
    CUdeviceptr as Ptr, CUmodule, CUstream, CudaDriver, CudaGraph, CudaKernelArgument as Arg,
    CudaKernelStage,
};
use std::{env, error::Error, fs, path::Path};

type Result<T> = std::result::Result<T, Box<dyn Error>>;
const N: usize = 29;
const BLOCK: u32 = 256;
const PARTIAL: u32 = 1024;
const SAMPLES: usize = 25;

fn main() -> Result<()> {
    let mut args = env::args_os().skip(1);
    let cubin = args.next().ok_or("expected module")?;
    let directory = args.next().ok_or("expected target batch")?;
    let sample = Sample::load(Path::new(&directory))?;
    let device = CudaDriver::new()?;
    device.in_context(|| {
        let module = device.load_cubin(Path::new(&cubin))?;
        let buffers = Batch::upload(&device, &sample)?;
        let graph = buffers.graph(&device, module)?;
        let mut timer = device.graph_timer()?;
        // SAFETY: all buffers live until after the last synchronized graph launch.
        unsafe { timer.measure(&graph, CUstream::null())? };
        let first = buffers.verify(&device, &sample)?;
        let mut times = [0u128; SAMPLES];
        for timing in &mut times {
            // SAFETY: the same checked graph uses the same live buffers.
            *timing = unsafe { timer.measure(&graph, CUstream::null())? }.as_nanos();
        }
        let last = buffers.verify(&device, &sample)?;
        if first != last {
            return Err("different projection errors on replay".into());
        }
        times.sort_unstable();
        println!(
            "{} target coordinates, maximum absolute error {first:.3e}, \
             median {} ns over {SAMPLES} graph launches",
            sample.action.len(),
            times[SAMPLES / 2]
        );
        Ok(())
    })
}

fn load(dir: &Path, name: &str, count: usize) -> Result<Vec<f32>> {
    let bytes = fs::read(dir.join(format!("{name}.f32")))?;
    if bytes.len() != count * 4 {
        return Err(format!("wrong {name} length").into());
    }
    let values: Vec<_> = bytes
        .as_chunks::<4>()
        .0
        .iter()
        .copied()
        .map(f32::from_le_bytes)
        .collect();
    if values.iter().any(|x| !x.is_finite()) {
        return Err(format!("nonfinite {name}").into());
    }
    Ok(values)
}

struct Sample {
    gradient: Vec<f32>,
    scale: Vec<f32>,
    action: Vec<f32>,
    target: Vec<f32>,
    weight: Vec<f32>,
}

impl Sample {
    fn load(dir: &Path) -> Result<Self> {
        let rows = usize::try_from(fs::metadata(dir.join("weights.f32"))?.len() / 4)?;
        if rows == 0 || rows > (u32::MAX as usize - BLOCK as usize * PARTIAL as usize) / N {
            return Err("expected a nonempty batch with checked indexing".into());
        }
        let scale = load(dir, "scale", N)?;
        if scale.iter().any(|&v| v <= 0.) {
            return Err("nonpositive action scale".into());
        }
        Ok(Self {
            action: load(dir, "action", N * rows)?,
            gradient: load(dir, "loss_gradient", N * rows)?,
            scale,
            target: load(dir, "target", N * rows)?,
            weight: load(dir, "weights", rows)?,
        })
    }
}

struct Batch {
    rows: u32,
    loss: Ptr,
    scale: Ptr,
    action: Ptr,
    weight: Ptr,
    target: Ptr,
    norms: Ptr,
    state: Ptr,
    partial: Ptr,
}

impl Batch {
    fn upload(driver: &CudaDriver, batch: &Sample) -> Result<Self> {
        let data = |values: &[f32]| -> Result<Ptr> {
            let dst = driver.alloc::<f32>(values.len())?;
            driver.copy_h2d(dst, values)?;
            Ok(dst)
        };
        let n = batch.weight.len();
        Ok(Self {
            rows: n.try_into()?,
            loss: data(&batch.gradient)?,
            scale: data(&batch.scale)?,
            action: data(&batch.action)?,
            weight: data(&vec![f32::NAN; n])?,
            target: data(&vec![f32::NAN; n * N])?,
            norms: driver.alloc::<f32>(n)?,
            partial: driver.alloc::<f32>(PARTIAL as usize)?,
            state: driver.alloc_bytes(32)?,
        })
    }

    fn graph<'d>(&self, driver: &'d CudaDriver, module: CUmodule) -> Result<CudaGraph<'d>> {
        use Arg::{Address as A, Float32 as F, Unsigned as U};
        let cells = self.rows * N as u32;
        let s = self.state;
        let tiles = PARTIAL.min(cells.div_ceil(BLOCK));
        let calls = [
            (
                "target_lengths",
                self.rows.div_ceil(BLOCK),
                BLOCK,
                vec![A(self.loss), A(self.norms), U(self.rows), A(s)],
            ),
            (
                "target_middle",
                2,
                512,
                vec![A(self.norms), U(self.rows), A(s)],
            ),
            ("target_limit", 1, 1, vec![A(s), F(3.)]),
            (
                "target_energy",
                tiles,
                BLOCK,
                vec![
                    A(self.loss),
                    A(self.scale),
                    A(self.norms),
                    U(cells),
                    A(s),
                    A(self.partial),
                ],
            ),
            (
                "target_gain",
                1,
                BLOCK,
                vec![A(self.partial), U(tiles), A(s), F(0.03)],
            ),
            (
                "target_apply",
                cells.div_ceil(BLOCK),
                BLOCK,
                vec![
                    A(self.loss),
                    A(self.scale),
                    A(self.norms),
                    A(self.action),
                    U(cells),
                    A(s),
                    A(self.target),
                    A(self.weight),
                ],
            ),
        ];
        let order: Vec<_> = (0..calls.len()).collect();
        let mut stages = Vec::with_capacity(calls.len());
        for (i, (name, grid, block, args)) in calls.iter().enumerate() {
            stages.push(CudaKernelStage {
                function: driver.get_function(module, name)?,
                grid: [*grid, 1, 1],
                block: [*block, 1, 1],
                shared_bytes: 0,
                arguments: args,
                predecessors: &order[i.saturating_sub(1)..i],
            });
        }
        // SAFETY: The validated shapes match the generated operator ABI.
        // All scratch and outputs are allocated for this grid. Every stage
        // that consumes partials or summary data follows its producer.
        Ok(unsafe { driver.build_kernel_graph(&stages)? })
    }

    fn verify(&self, driver: &CudaDriver, batch: &Sample) -> Result<f32> {
        let mut state = [0_u8; 32];
        driver.copy_bytes_d2h(&mut state, self.state)?;
        let active = u32::from_le_bytes(state[0..4].try_into()?);
        let status = u32::from_le_bytes(state[16..20].try_into()?);
        if status != 0 || active as usize != batch.weight.iter().filter(|&&x| x > 0.).count() {
            return Err(format!("target status {status}, {active} active").into());
        }
        let mut weights = vec![0.; batch.weight.len()];
        driver.copy_d2h(&mut weights, self.weight)?;
        if weights != batch.weight {
            return Err("different regression mask".into());
        }
        let mut target = vec![0_f32; batch.target.len()];
        driver.copy_d2h(&mut target, self.target)?;
        let mut max_error = 0_f32;
        for (i, (&expected, &value)) in batch.target.iter().zip(&target).enumerate() {
            let delta = (expected - value).abs();
            if !value.is_finite() || delta > 2e-6 * (1. + expected.abs()) {
                return Err(format!("action target {i} differs: {value} vs {expected}").into());
            }
            max_error = max_error.max(delta);
        }
        Ok(max_error)
    }
}
