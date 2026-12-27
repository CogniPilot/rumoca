// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Buffers between the generated G1 task and the reusable PPO learner.

use super::{Args, Result, backend::Physics, download, intervals::Intervals};
use crate::mjlab_learner::environment::{Environment, Ports};
use rumoca_exec_cuda::{
    CUdeviceptr, CUmodule, CUstream, CudaDriver, CudaGraph, CudaKernelArgument as Arg,
    CudaKernelStage,
};
use std::{
    fs::{self, File},
    io::{BufWriter, Write},
    path::Path,
};

pub(super) struct Task<'d> {
    driver: &'d CudaDriver,
    apply: CudaGraph<'d>,
    collect: CudaGraph<'d>,
    reset: CudaGraph<'d>,
    physics: Physics<'d>,
    action: CUdeviceptr,
    signals: CUdeviceptr,
    errors: CUdeviceptr,
    worlds: u32,
    next: usize,
    state_trace: Option<BufWriter<File>>,
    intervals: Option<Intervals>,
}

fn kernel<'d>(
    driver: &'d CudaDriver,
    module: CUmodule,
    name: &str,
    n: u32,
    addresses: &[CUdeviceptr],
    reset: Option<bool>,
) -> Result<CudaGraph<'d>> {
    let mut arguments = addresses
        .iter()
        .copied()
        .map(Arg::Address)
        .collect::<Vec<_>>();
    arguments.push(Arg::Unsigned(n));
    arguments.extend(reset.map(|flag| Arg::Unsigned(flag.into())));
    let stage = CudaKernelStage {
        function: driver.get_function(module, name)?,
        grid: [n.div_ceil(128), 1, 1],
        block: [128, 1, 1],
        shared_bytes: 0,
        arguments: &arguments,
        predecessors: &[],
    };
    // SAFETY: These are the two generated walking_ports entry signatures.
    // The driver copies arguments and owns the allocations until shutdown.
    Ok(unsafe { driver.build_kernel_graph(&[stage])? })
}

impl<'d> Task<'d> {
    pub(super) fn new(driver: &'d CudaDriver, physics: Physics<'d>, args: &Args) -> Result<Self> {
        let n = args.worlds;
        let task = driver.load_cubin(&args.task)?;
        let action = driver.alloc::<f64>(n as usize * 29)?;
        let signals = driver.alloc::<f64>(n as usize * 34)?;
        let errors = driver.alloc_bytes(n as usize * 4)?;
        let [q, v, w, u, _, _] = physics.inputs;
        let [oq, ov, ow, status] = physics.outputs;
        let apply = kernel(
            driver,
            task,
            "walking_target",
            n,
            &[action, u, errors],
            None,
        )?;
        let entry = if physics.packed {
            "walking_step_packed"
        } else {
            "walking_step_separate"
        };
        let ports = [oq, ov, ow, status, u, q, v, w, signals, errors];
        let collect = kernel(driver, task, entry, n, &ports, Some(false))?;
        let reset = kernel(driver, task, entry, n, &ports, Some(true))?;
        physics.ground(driver)?;
        let state_trace = args
            .capture
            .as_ref()
            .map(|dir| -> Result<_> {
                fs::create_dir(dir)?;
                Ok(BufWriter::new(File::create_new(dir.join("physics.bin"))?))
            })
            .transpose()?;
        Ok(Self {
            driver,
            apply,
            collect,
            reset,
            physics,
            action,
            signals,
            errors,
            worlds: n,
            next: 0,
            state_trace,
            intervals: Intervals::new(args)?,
        })
    }

    pub(super) fn finish(self) -> Result<()> {
        if let Some(intervals) = self.intervals {
            intervals.finish()?;
        }
        Ok(())
    }

    fn enqueue(graph: &CudaGraph<'_>) -> Result<()> {
        // SAFETY: All task buffers persist on the same device. The learner
        // publishes and consumes them serially on the default stream.
        unsafe {
            graph.enqueue(CUstream::null())?;
        }
        Ok(())
    }
}

impl Environment for Task<'_> {
    fn start(&mut self) -> Result<Ports> {
        self.reset()?;
        Ok(Ports {
            observation: self.signals,
            reward: self.signals + 32 * 8,
            done: self.signals + 33 * 8,
            action: self.action,
            output_stride: 34,
            parameter_stride: 29,
            worlds: self.worlds,
        })
    }

    fn reset(&mut self) -> Result<()> {
        self.next = 0;
        Self::enqueue(&self.reset)
    }

    fn resume(&mut self) -> Result<()> {
        if self.next != super::mjlab_learner::STEPS {
            return Err("incomplete G1 rollout".into());
        }
        self.next = 0;
        Ok(())
    }

    fn check_rollout(&mut self, _: &Path) -> Result<()> {
        Err("the G1 arm advances its own physics".into())
    }

    fn check_final(&self, _: &Path, _: &[f32]) -> Result<()> {
        Err("G1 comparisons use paired live captures".into())
    }

    fn advance(&mut self, step: usize) -> Result<()> {
        self.step(step)
    }

    fn step(&mut self, step: usize) -> Result<()> {
        if step != self.next {
            return Err("wrong action order".into());
        }
        self.next += 1;
        Self::enqueue(&self.apply)?;
        self.physics.enqueue()?;
        if let Some(trace) = &mut self.state_trace {
            self.driver.synchronize()?;
            let values = self.physics.read_state(self.driver)?;
            if values.iter().any(|v| !v.is_finite()) {
                return Err("nonfinite G1 rollout state".into());
            }
            let raw = values
                .into_iter()
                .flat_map(f32::to_le_bytes)
                .collect::<Vec<_>>();
            trace.write_all(&raw)?;
            if let Some(intervals) = &mut self.intervals {
                intervals.sample(self.driver, self.physics.inputs, &raw)?;
            }
        }
        Self::enqueue(&self.collect)
    }

    fn audit(&mut self, _: bool) -> Result<usize> {
        self.driver.synchronize()?;
        if let Some(trace) = &mut self.state_trace {
            trace.flush()?;
        }
        let n = self.worlds as usize;
        let mut status = vec![0u8; 4 * n];
        self.driver.copy_bytes_d2h(&mut status, self.errors)?;
        if let Some(index) = status.iter().position(|v| *v != 0) {
            return Err(format!("G1 physics or task failed in world {}", index / 4).into());
        }
        for (index, width) in [36, 35, 35].into_iter().enumerate() {
            let data = download(self.driver, self.physics.inputs[index], n * width)?;
            if !data.iter().all(|v| v.is_finite()) {
                return Err("non-finite G1 state".into());
            }
        }
        if self.next != super::mjlab_learner::STEPS {
            return Err("short final rollout".into());
        }
        Ok(0)
    }
}
