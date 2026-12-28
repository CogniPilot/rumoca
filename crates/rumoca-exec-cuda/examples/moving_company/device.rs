// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{HORIZON, PARAMETERS, Result, STATE_WORDS};
use crate::action_targets::graph::{Batch, PARTIAL, PROJECTION};
use rumoca_exec_cuda::{
    CUdeviceptr as Ptr, CUmodule, CUstream, CudaDriver, CudaGraph,
    CudaKernelArgument::{self as Arg, Address as A, Float32 as F, Unsigned as U},
    CudaKernelStage,
};

fn graph<'d>(
    d: &'d CudaDriver,
    module: CUmodule,
    calls: &[(&str, u32, Vec<Arg>)],
) -> Result<CudaGraph<'d>> {
    let order: Vec<_> = (0..calls.len()).collect();
    let mut stages = Vec::new();
    for (i, (name, grid, args)) in calls.iter().enumerate() {
        stages.push(CudaKernelStage {
            function: d.get_function(module, name)?,
            grid: [*grid, 1, 1],
            block: [128, 1, 1],
            shared_bytes: 0,
            arguments: args,
            predecessors: &order[i.saturating_sub(1)..i],
        });
    }
    // SAFETY: stage signatures and row capacities are fixed by Training::new.
    // The ordered graph only references buffers retained by this driver.
    Ok(unsafe { d.build_kernel_graph(&stages)? })
}

pub(super) struct Training<'d> {
    d: &'d CudaDriver,
    record: CudaGraph<'d>,
    projection: CudaGraph<'d>,
    fit: CudaGraph<'d>,
    weights: Ptr,
    lanes: Ptr,
    states: Ptr,
    pub(super) trace: Vec<f32>,
}

fn upload(d: &CudaDriver, values: &[f32]) -> Result<Ptr> {
    let buf = d.alloc::<f32>(values.len())?;
    d.copy_h2d(buf, values)?;
    Ok(buf)
}

impl<'d> Training<'d> {
    pub(super) fn new(
        d: &'d CudaDriver,
        module: CUmodule,
        count: usize,
        init: &[f32],
    ) -> Result<Self> {
        if !(1..=8192).contains(&count) || init.len() != PARAMETERS {
            return Err("unsupported shape".into());
        }
        let rows = count * HORIZON;
        let trace = vec![0.; count * STATE_WORDS];
        let alloc = |n| d.alloc::<f32>(n);
        let lanes = alloc(count * 4)?;
        let states = alloc(trace.len())?;
        let obs = alloc(rows * 8)?;
        let weights = upload(d, init)?;
        let batch = Batch {
            rows: rows as u32,
            loss: alloc(rows * 2)?,
            scale: upload(d, &[1.35 * 0.38 * 0.38, 0.152])?,
            action: alloc(rows * 2)?,
            weight: alloc(rows)?,
            target: alloc(rows * 2)?,
            norms: alloc(rows)?,
            state: d.alloc_bytes(PROJECTION)?,
            partial: alloc(PARTIAL as usize)?,
        };
        let record = graph(
            d,
            module,
            &[(
                "record_window",
                (count as u32).div_ceil(128),
                vec![
                    A(lanes),
                    A(weights),
                    A(states),
                    A(obs),
                    A(batch.action),
                    A(batch.loss),
                    U(count as u32),
                    U(HORIZON as u32),
                ],
            )],
        )?;
        let projection = batch.graph(d, module, 2, 0.004)?;
        let blocks = rows.div_ceil(128);
        let partials = alloc(blocks * PARAMETERS)?;
        let zeros = || upload(d, &[0.; PARAMETERS]);
        let fit = graph(
            d,
            module,
            &[
                (
                    "regress",
                    blocks as u32,
                    vec![
                        A(weights),
                        A(obs),
                        A(batch.target),
                        A(batch.weight),
                        A(partials),
                        U(rows as u32),
                    ],
                ),
                (
                    "fit",
                    PARAMETERS as u32,
                    vec![
                        A(weights),
                        A(zeros()?),
                        A(zeros()?),
                        A(partials),
                        A(batch.state),
                        U(blocks as u32),
                        A(zeros()?),
                        F(0.0025),
                    ],
                ),
            ],
        )?;
        Ok(Self {
            d,
            record,
            projection,
            fit,
            weights,
            lanes,
            states,
            trace,
        })
    }

    pub(super) fn rollout(&mut self, lanes: &[f32], passes: usize) -> Result<()> {
        if lanes.len() != self.trace.len() / STATE_WORDS * 4 {
            return Err("unexpected lane count".into());
        }
        self.d.copy_h2d(self.lanes, lanes)?;
        // SAFETY: resident buffers are private to this trainer. The same stream
        // orders the rollout, target computation, and every optimizer pass.
        unsafe {
            let stream = CUstream::null();
            self.record.enqueue(stream)?;
            if passes > 0 {
                self.projection.enqueue(stream)?;
                for _ in 0..passes {
                    self.fit.enqueue(stream)?;
                }
            }
        }
        self.d.synchronize()?;
        self.d.copy_d2h(&mut self.trace, self.states)?;
        if !self.trace.iter().all(|x| x.is_finite()) {
            return Err("nonfinite rollout".into());
        }
        Ok(())
    }

    pub(super) fn policy(&self) -> Result<Vec<f32>> {
        let mut values = vec![0.0_f32; PARAMETERS];
        self.d.copy_d2h(&mut values, self.weights)?;
        if !values.iter().all(|x| x.is_finite()) {
            return Err("nonfinite policy".into());
        }
        Ok(values)
    }
}
