// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Persistent parameters, reverse pass and Adam state for one network.

mod audit;
mod hidden;

use super::{
    Blas, Buffer, Checks, CudaGraphSection, INPUTS, Layout, Operators, Pass, Result, STEPS,
    clip::Clip, environment::Bridge, launch, normalization::reduction_blocks, rollout::Rollout,
    update_checks::UpdateChecks,
};
use hidden::Hidden;
use rumoca_exec_cuda::{CUfunction, CUmodule, CUstream, CudaDriver};
use std::path::Path;

pub(super) struct Reverse {
    module: CUmodule,
    worker_limit: u32,
    bias: CUfunction,
    reductions: Option<ReductionLimits>,
    elu: CUfunction,
    adam: CUfunction,
}

struct ReductionLimits {
    aligned: u32,
    paired: u32,
    unaligned: u32,
    partials: u32,
}

// ATen Reduce.cuh setReduceConfig, for contiguous FP32 rows. Reproduce the
// worker tree per column even when ATen vectorizes multiple adjacent columns.
impl ReductionLimits {
    fn groups(&self, rows: u32, cols: u32) -> Result<(u32, u32)> {
        let (width, height, capacity) = match cols {
            128 | 256 | 512 => (128, 4, self.aligned),
            3..32 => {
                let width = 1 << cols.ilog2();
                let capacity = match super::normalization::column_vector(cols) {
                    4 => self.aligned,
                    2 => self.paired,
                    _ => self.unaligned,
                };
                (width, 512 / width, capacity)
            }
            1 => return Ok((1, 1)),
            _ => return Err("unexpected policy gradient width".into()),
        };
        if rows < (height * 16).min(256) {
            return Ok((1, 1));
        }
        let groups = reduction_blocks(capacity, cols.div_ceil(width), rows.div_ceil(height));
        if groups > self.partials {
            return Err("policy reduction exceeds the compiled partial buffer".into());
        }
        Ok((height, groups))
    }
}

fn contiguous_threads(rows: u32) -> u32 {
    // At most 49,152 rows per minibatch, so no second CTA is needed.
    if rows < 128 {
        32
    } else {
        (1 << (rows / 4).ilog2()).min(512)
    }
}

impl Reverse {
    pub(super) fn new(driver: &CudaDriver, module: CUmodule) -> Result<Self> {
        let reductions = match driver.optional_global_u32(module, "MlpBiasPartialsV1")? {
            Some(partials) => Some(ReductionLimits {
                aligned: driver.thread_capacity_blocks(128)?,
                paired: driver.thread_capacity_blocks(256)?,
                unaligned: driver.thread_capacity_blocks(512)?,
                partials,
            }),
            None => None,
        };
        let symbol = if reductions.is_some() {
            "mlp_bias_grad_ordered"
        } else {
            "mlp_bias_grad"
        };
        Ok(Self {
            module,
            worker_limit: driver
                .optional_global_u32(module, "MlpBiasWorkersV1")?
                .unwrap_or(32),
            bias: driver.get_function(module, symbol)?,
            reductions,
            elu: driver.get_function(module, "mlp_elu_grad")?,
            adam: driver.get_function(module, "mlp_adam")?,
        })
    }

    pub(super) fn sum_threads(&self, rows: u32) -> u32 {
        if self.reductions.is_some() {
            contiguous_threads(rows)
        } else {
            32
        }
    }

    pub(super) fn sum_columns(
        &self,
        stream: CUstream,
        x: &Buffer<'_>,
        out: &Buffer<'_>,
    ) -> Result<()> {
        let cols = u32::try_from(out.count)?;
        let rows = u32::try_from(x.count / out.count)?;
        if let Some(limits) = &self.reductions {
            let (workers, groups) = limits.groups(rows, cols)?;
            if workers > self.worker_limit {
                return Err("rebuild the PPO gradient module for multi-warp action heads".into());
            }
            let (grid, block) = if cols == 1 {
                (1, contiguous_threads(rows))
            } else if groups == 1 && workers <= 32 {
                ((cols * workers).div_ceil(128), 128)
            } else {
                (cols, (groups * workers).next_multiple_of(32).min(512))
            };
            return launch(
                x.driver,
                self.bias,
                stream,
                grid,
                block,
                &[x, out],
                &[rows, cols, workers, groups],
            );
        }
        // Replayed cubins without MlpBiasPartialsV1 use the original ABI.
        if rows >= 2048 && cols > 1 {
            return launch(
                x.driver,
                self.bias,
                stream,
                cols.div_ceil(8),
                256,
                &[x, out],
                &[rows, cols],
            );
        }
        let block = if cols == 1 { 32 } else { 128 };
        let workers = if cols.is_multiple_of(4) && rows >= 64 {
            4
        } else {
            1
        };
        launch(
            x.driver,
            self.bias,
            stream,
            (cols * workers).div_ceil(block),
            block,
            &[x, out],
            &[rows, cols],
        )
    }
}

struct State<'a> {
    name: String,
    grad: Buffer<'a>,
    clipped: Buffer<'a>,
    first: Buffer<'a>,
    second: Buffer<'a>,
}

impl<'a> State<'a> {
    fn new(name: String, param: &Buffer<'a>) -> Result<Self> {
        let make = || Buffer::matrix(param.driver, 1, param.count.try_into()?);
        let first = make()?;
        let second = make()?;
        let zeros = vec![0.0f32; param.count];
        param.driver.copy_h2d(first.data, &zeros)?;
        param.driver.copy_h2d(second.data, &zeros)?;
        Ok(Self {
            name,
            grad: make()?,
            clipped: make()?,
            first,
            second,
        })
    }
}

pub(super) struct Network<'a> {
    pub(super) pass: Pass<'a>,
    pub(super) scale: Option<Buffer<'a>>,
    pub(super) grad_affine: Vec<Buffer<'a>>,
    grad_elu: Vec<Buffer<'a>>,
    params: Vec<State<'a>>,
    hidden: Option<Hidden<'a>>,
    clip: Clip<'a>,
    checks: Checks,
}

fn parameters<'s, 'a>(pass: &'s Pass<'a>, scale: Option<&'s Buffer<'a>>) -> Vec<&'s Buffer<'a>> {
    scale
        .into_iter()
        .chain(
            pass.layers
                .iter()
                .flat_map(|l| [l.weight.as_ref(), l.bias.as_ref()]),
        )
        .collect()
}

impl<'a> Network<'a> {
    pub(super) fn start(
        ops: &Operators<'a>,
        blas: &Blas<'_>,
        rev: &Reverse,
        dir: &Path,
        rollout: &Rollout<'_>,
        outputs: u32,
        mut bridge: Option<Bridge<'_>>,
    ) -> Result<Self> {
        let driver = ops.driver;
        let mut widths = INPUTS;
        widths[0] = if outputs == 1 {
            rollout.layout.critic
        } else {
            rollout.layout.actor
        };
        let pass = Pass::with_inputs(driver, rollout.worlds, widths, outputs)?;
        pass.load_weights(&dir.join("000"))?;
        let mut scale = None;
        if outputs > 1 {
            let sigma = Buffer::matrix(driver, 1, outputs)?;
            sigma.load(&dir.join("000"), "std_param")?;
            scale = Some(sigma);
        }
        let mut checks = Checks::default();
        // This graph outlives no input or activation. It is retired before
        // the batch allocation changes to the PPO minibatch size.
        let graph = unsafe {
            driver.build_graph_with_capture(&[CudaGraphSection::Capture], |_, s| {
                pass.forward(ops, blas, s)
            })?
        };
        for call in 0..STEPS + usize::from(outputs == 1) {
            let input = dir.join(format!("{call:03}"));
            rollout.feed(&pass, call)?;
            unsafe {
                graph.enqueue(CUstream::null())?;
            }
            rollout.record(&pass, scale.as_ref(), call)?;
            driver.synchronize()?;
            pass.observations.verify(&input, "input")?;
            pass.check(&input, &mut checks)?;
            if let Some(env) = &mut bridge {
                env.advance(rollout, call)?;
            }
        }
        drop(graph);
        if outputs > 1 && rollout.layout.per_step() {
            // There is no actor inference at the critic's bootstrap step.
            rollout.feed(&pass, STEPS)?;
            driver.synchronize()?;
        }
        Self::training(pass.with_rows(rollout.rows)?, scale, rev, checks)
    }

    pub(super) fn training(
        pass: Pass<'a>,
        scale: Option<Buffer<'a>>,
        rev: &Reverse,
        checks: Checks,
    ) -> Result<Self> {
        let driver = pass.observations.driver;
        let rows = pass.rows;
        let mut params = Vec::new();
        if let Some(sigma) = &scale {
            params.push(State::new("std_param".into(), sigma)?);
        }
        let mut grad_affine = Vec::new();
        let mut grad_elu = Vec::new();
        for (index, layer) in pass.layers.iter().enumerate() {
            let width = layer.bias.count.try_into()?;
            params.push(State::new(format!("w{index}"), &layer.weight)?);
            params.push(State::new(format!("b{index}"), &layer.bias)?);
            grad_affine.push(Buffer::matrix(driver, rows, width)?);
            if layer.activation.is_some() {
                grad_elu.push(Buffer::matrix(driver, rows, width)?);
            }
        }
        let hidden = Hidden::new(&pass, rev)?;
        let clip = Clip::new(driver, rev.module, &parameters(&pass, scale.as_ref()))?;
        Ok(Self {
            pass,
            scale,
            grad_affine,
            grad_elu,
            params,
            hidden,
            clip,
            checks,
        })
    }

    pub(super) fn reset(&self, dir: &Path) -> Result<()> {
        self.pass.load_weights(dir)?;
        self.pass.normalizer.reset()?;
        if let Some(scale) = &self.scale {
            scale.load(dir, "std_param")?;
        }
        for state in &self.params {
            let zeros = vec![0.0f32; state.first.count];
            for value in [&state.first, &state.second] {
                value.driver.copy_h2d(value.data, &zeros)?;
            }
        }
        Ok(())
    }

    pub(super) fn scale_gradient(&self) -> &Buffer<'a> {
        &self.params[0].grad
    }

    pub(super) fn optimizer_arrays(&self) -> impl Iterator<Item = [&Buffer<'a>; 4]> {
        parameters(&self.pass, self.scale.as_ref())
            .into_iter()
            .zip(&self.params)
            .map(|(param, state)| [param, &state.first, &state.second, &state.clipped])
    }

    pub(super) fn backward(
        &self,
        ops: &Operators<'_>,
        blas: &Blas<'_>,
        rev: &Reverse,
        stream: CUstream,
    ) -> Result<()> {
        let offset = usize::from(self.scale.is_some());
        for i in (0..self.pass.layers.len()).rev() {
            let grad = &self.grad_affine[i];
            let dx = i.checked_sub(1).map(|j| self.grad_elu[j].data);
            let param = offset + 2 * i;
            let w = &self.params[param].grad;
            let b = &self.params[param + 1].grad;
            let affine = &self.pass.layers[i].affine;
            let upstream = self.grad_elu.get(i);
            let fused = upstream.zip(self.hidden.as_ref());
            if let Some((adjoint, hidden)) = fused {
                hidden.backward(stream, i, affine, adjoint, grad, b)?;
            } else if let Some(adjoint) = upstream {
                ops.pointwise(rev.elu, stream, &[affine, adjoint], grad)?;
            }
            // All gradient matrices have the dimensions of their primal
            // buffers. Graph capture uses one stream and persistent storage.
            unsafe {
                blas.backward(self.pass.linear(i)?, grad.data, w.data, dx, stream)?;
            }
            if fused.is_none() {
                rev.sum_columns(stream, grad, b)?;
            }
        }
        let grads: Vec<_> = self.params.iter().map(|p| &p.grad).collect();
        let clipped: Vec<_> = self.params.iter().map(|p| &p.clipped).collect();
        self.clip.run(stream, &grads, &clipped)
    }

    pub(super) fn step(
        &self,
        rev: &Reverse,
        stream: CUstream,
        corrections: &Buffer<'_>,
    ) -> Result<()> {
        for (param, state) in parameters(&self.pass, self.scale.as_ref())
            .into_iter()
            .zip(&self.params)
        {
            let cells = u32::try_from(param.count)?;
            launch(
                param.driver,
                rev.adam,
                stream,
                cells.div_ceil(256),
                256,
                &[
                    param,
                    &state.clipped,
                    &state.first,
                    &state.second,
                    corrections,
                ],
                &[cells],
            )?;
        }
        Ok(())
    }

    pub(super) fn compare(&mut self, dir: &Path, checks: &mut UpdateChecks) -> Result<()> {
        self.pass.check(dir, &mut self.checks)?;
        for i in (0..self.grad_affine.len()).rev() {
            if let Some(upstream) = self.grad_elu.get(i) {
                checks.compare(dir, &format!("grad_elu{i}"), upstream)?;
            }
            checks.compare(dir, &format!("grad_affine{i}"), &self.grad_affine[i])?;
        }
        for (param, state) in parameters(&self.pass, self.scale.as_ref())
            .into_iter()
            .zip(&self.params)
        {
            for (name, tensor) in [
                ("grad", &state.grad),
                ("clipped", &state.clipped),
                ("first", &state.first),
                ("second", &state.second),
                ("updated", param),
            ] {
                checks.compare(dir, &format!("{name}_{}", state.name), tensor)?;
            }
        }
        Ok(())
    }

    pub(super) fn finish(self, worlds: usize, layout: Layout, outputs: u32) -> Result<()> {
        if layout.per_step() {
            self.checks.finish_split(worlds, layout, outputs)
        } else {
            self.checks.finish(worlds, outputs)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn scalar_sums_follow_the_vectorized_width() {
        for (worlds, threads) in [
            (1, 32),
            (2, 32),
            (3, 32),
            (4, 32),
            (32, 32),
            (64, 64),
            (128, 128),
            (256, 256),
            (8192, 512),
        ] {
            assert_eq!(contiguous_threads(worlds * 6), threads);
        }
    }

    #[test]
    fn column_sums_split_rows_before_splitting_blocks() -> Result<()> {
        let mut limits = ReductionLimits {
            aligned: 984,
            paired: 492,
            unaligned: 246,
            partials: 1024,
        };
        assert_eq!(limits.groups(24, 512)?, (1, 1));
        assert_eq!(limits.groups(192, 512)?, (4, 1));
        assert_eq!(limits.groups(192, 29)?, (1, 1));
        assert_eq!(limits.groups(96, 15)?, (1, 1));
        assert_eq!(limits.groups(256, 15)?, (64, 1));
        assert_eq!(limits.groups(6144 * 6, 15)?, (64, 36));
        assert_eq!(limits.groups(4096 * 6, 14)?, (64, 24));
        assert_eq!(limits.groups(4096 * 6, 16)?, (32, 48));
        assert_eq!(limits.groups(1536, 29)?, (32, 1));
        for cols in [128, 256, 512] {
            assert_eq!(limits.groups(1536, cols)?, (4, 24));
        }
        assert_eq!(limits.groups(49152, 128)?, (4, 768));
        assert_eq!(limits.groups(49152, 512)?, (4, 246));
        assert_eq!(limits.groups(49152, 29)?, (32, 96));
        limits.partials = 23;
        assert!(limits.groups(1536, 512).is_err());
        Ok(())
    }
}
