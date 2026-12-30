// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A single minibatch graph reused for every epoch, with a shared KL schedule.

mod clip_edges;
#[allow(
    dead_code,
    reason = "Only the mjlab_update cdylib serves external PPO buffers"
)]
pub(crate) mod external;
#[allow(
    dead_code,
    reason = "Only the native plant runner owns a resident learner"
)]
pub(crate) mod resident;
mod timing;
pub(super) use timing::Timing;

use super::{
    Blas, Buffer, CudaGraphSection, EPOCHS, Layout, MINIBATCHES, Operators, Result, STEPS,
    environment::{Bridge, Environment},
    launch,
    network::{Network, Reverse},
    rollout::{ACTIONS, Gather, Inputs, Rollout},
    update_checks::UpdateChecks,
};
use rumoca_exec_cuda::{CUfunction, CUmodule, CUstream, CudaDriver, CudaGraph};
use std::path::Path;

const BATCHES: usize = EPOCHS * MINIBATCHES;
const METRICS: usize = 3;

struct Batch<'a> {
    actions: Buffer<'a>,
    old_mean: Buffer<'a>,
    old_std: Buffer<'a>,
    old_log: Buffer<'a>,
    advantages: Buffer<'a>,
    old_values: Buffer<'a>,
    returns: Buffer<'a>,
    grad_scale: Buffer<'a>,
    terms: Buffer<'a>,
    metrics: Buffer<'a>,
    mean: Buffer<'a>,
    rate: Buffer<'a>,
    corrections: Buffer<'a>,
    steps: Buffer<'a>,
    policy: CUfunction,
    value: CUfunction,
    means: CUfunction,
    schedule: CUfunction,
}

impl<'a> Batch<'a> {
    fn new(
        driver: &'a CudaDriver,
        grad: CUmodule,
        sched: CUmodule,
        rows: u32,
        outputs: u32,
    ) -> Result<Self> {
        let tensor = |cols| Buffer::matrix(driver, rows, cols);
        let rate = Buffer::matrix(driver, 1, 2)?;
        let steps = Buffer::matrix(driver, 1, 1)?;
        let batch = Self {
            actions: tensor(outputs)?,
            old_mean: tensor(outputs)?,
            old_std: tensor(outputs)?,
            old_log: tensor(1)?,
            advantages: tensor(1)?,
            old_values: tensor(1)?,
            returns: tensor(1)?,
            grad_scale: tensor(outputs)?,
            terms: tensor((METRICS + 1) as u32)?,
            metrics: Buffer::matrix(driver, BATCHES as u32, METRICS as u32)?,
            mean: Buffer::matrix(driver, 1, 1)?,
            rate,
            corrections: Buffer::matrix(driver, 1, 2)?,
            steps,
            policy: driver.get_function(grad, "mlp_actor_grad_metrics")?,
            value: driver.get_function(grad, "mlp_value_grad_metrics")?,
            means: driver.get_function(grad, "mlp_batch_means")?,
            schedule: driver.get_function(sched, "mlp_schedule")?,
        };
        batch.reset()?;
        Ok(batch)
    }

    fn reset(&self) -> Result<()> {
        let driver = self.rate.driver;
        driver.copy_h2d(self.rate.data, &[0.001f64])?;
        driver.copy_bytes_h2d(self.steps.data, &0u32.to_le_bytes())?;
        driver.copy_h2d(self.metrics.data, &[f32::NAN; BATCHES * METRICS])?;
        Ok(())
    }

    fn metrics(&self, expected: u32) -> Result<[f64; 4]> {
        let driver = self.rate.driver;
        let mut rate = [0.0f64];
        let mut step = [0u8; 4];
        driver.copy_d2h(&mut rate, self.rate.data)?;
        driver.copy_bytes_d2h(&mut step, self.steps.data)?;
        if u32::from_le_bytes(step) != expected || !(1e-5..=1e-2).contains(&rate[0]) {
            return Err("invalid PPO learning rate or step after update".into());
        }
        let [value, surrogate, entropy] = self.loss_metrics()?;
        Ok([rate[0], value, surrogate, entropy])
    }

    /// RSL-RL averages the FP32 minibatch means in order using Python floats.
    /// Read the whole update once, after the final synchronized replay.
    fn loss_metrics(&self) -> Result<[f64; 3]> {
        let mut values = [0.0_f32; BATCHES * METRICS];
        self.metrics
            .driver
            .copy_d2h(&mut values, self.metrics.data)?;
        let mut totals = [0.0_f64; METRICS];
        for (index, batch) in values.as_chunks::<METRICS>().0.iter().enumerate() {
            if batch.iter().any(|v| !v.is_finite()) {
                return Err(format!("nonfinite PPO loss or entropy at minibatch {index}").into());
            }
            for (total, &value) in totals.iter_mut().zip(batch) {
                *total += f64::from(value);
            }
        }
        Ok(totals.map(|sum| sum / BATCHES as f64))
    }

    fn check_inputs(&self, dir: &Path) -> Result<()> {
        self.actions.verify(dir, "actions")?;
        self.old_mean.verify(dir, "old_mean")?;
        self.old_std.verify(dir, "old_std")?;
        self.old_log.verify(dir, "old_log_prob")?;
        self.advantages.verify(dir, "advantages")?;
        self.old_values.verify(dir, "old_values")?;
        self.returns.verify(dir, "returns")
    }

    fn loss_gradients(
        &self,
        actor: &Network<'_>,
        critic: &Network<'_>,
        rev: &Reverse,
        stream: CUstream,
    ) -> Result<()> {
        let driver = self.terms.driver;
        let rows = actor.pass.rows;
        let std = actor.scale.as_ref().ok_or("missing actor scale")?;
        launch(
            driver,
            self.policy,
            stream,
            rows,
            32,
            &[
                &self.actions,
                &actor.pass.layers[3].affine,
                std,
                &self.old_mean,
                &self.old_std,
                &self.old_log,
                &self.advantages,
                &actor.grad_affine[3],
                &self.grad_scale,
                &self.terms,
            ],
            &[rows],
        )?;
        rev.sum_columns(stream, &self.grad_scale, actor.scale_gradient())?;
        launch(
            driver,
            self.value,
            stream,
            rows.div_ceil(128),
            128,
            &[
                &critic.pass.layers[3].affine,
                &self.old_values,
                &self.returns,
                &critic.grad_affine[3],
                &self.terms,
            ],
            &[rows],
        )?;
        launch(
            driver,
            self.means,
            stream,
            (METRICS + 1) as u32,
            rev.sum_threads(rows),
            &[&self.terms, &self.mean, &self.metrics, &self.steps],
            &[rows, BATCHES as u32],
        )?;
        launch(
            driver,
            self.schedule,
            stream,
            1,
            1,
            &[&self.mean, &self.rate, &self.corrections, &self.steps],
            &[],
        )
    }
}

pub(super) fn verify_update(
    ops: [&Operators<'_>; 2],
    blas: &Blas<'_>,
    [gradient, schedule, returns]: [CUmodule; 3],
    capture: &Path,
    worlds: usize,
    layout: Layout,
    environment: Option<&mut dyn Environment>,
) -> Result<()> {
    let driver = ops[0].driver;
    clip_edges::check(driver, gradient, layout)?;
    let dir = capture.join("rollout");
    let rollout = Rollout::new(
        driver,
        gradient,
        returns,
        capture,
        worlds.try_into()?,
        if layout.per_step() {
            Inputs::Split(layout)
        } else if environment.is_some() {
            Inputs::LiveWithFixedDraws
        } else {
            Inputs::Recorded
        },
    )?;
    let bridge = environment
        .map(|env| Bridge::start(env, driver, gradient, &rollout))
        .transpose()?;
    let rows = rollout.rows;
    let rev = Reverse::new(driver, gradient)?;
    let batch = Batch::new(driver, gradient, schedule, rows, layout.actions)?;
    let mut actor = Network::start(
        ops[0],
        blas,
        &rev,
        &capture.join("actor"),
        &rollout,
        layout.actions,
        bridge,
    )?;
    let mut critic = Network::start(
        ops[1],
        blas,
        &rev,
        &capture.join("critic"),
        &rollout,
        1,
        None,
    )?;
    rollout.prepare(&dir)?;
    let mut checks = UpdateChecks::default();
    let graph = batch_graph(ops, blas, &rev, &rollout.source(), &batch, &actor, &critic)?;
    for i in 0..BATCHES {
        let a = capture.join(format!("actor/{:03}", STEPS + i));
        let c = capture.join(format!("critic/{:03}", STEPS + i + 1));
        unsafe {
            graph.enqueue(CUstream::null())?;
        }
        driver.synchronize()?;
        actor.pass.observations.verify(&a, "input")?;
        critic.pass.observations.verify(&c, "input")?;
        batch.check_inputs(&a)?;
        checks.rate(&a, &batch.rate)?;
        checks.rate(&c, &batch.rate)?;
        actor.compare(&a, &mut checks)?;
        critic.compare(&c, &mut checks)?;
    }
    drop(graph);
    let [value, surrogate, entropy] = batch.loss_metrics()?;
    println!("PPO update value {value}, surrogate {surrogate}, entropy {entropy}");
    rollout.finish(&dir, &actor.pass, &critic.pass)?;
    actor.finish(worlds, layout, layout.actions)?;
    critic.finish(worlds, layout, 1)?;
    checks.finish(worlds, layout)
}

fn batch_graph<'d>(
    [actor_ops, critic_ops]: [&Operators<'d>; 2],
    blas: &Blas<'_>,
    rev: &Reverse,
    source: &Gather<'_, '_>,
    batch: &Batch<'_>,
    actor: &Network<'_>,
    critic: &Network<'_>,
) -> Result<CudaGraph<'d>> {
    // The graph retains fixed device addresses. All parameters, moments and
    // schedule state stay live until the last synchronized invocation.
    unsafe {
        actor_ops.driver.build_graph_with_capture(
            &[CudaGraphSection::Capture],
            |_, stream| -> Result<()> {
                source.gather(
                    stream,
                    &batch.steps,
                    [
                        &actor.pass.observations,
                        &critic.pass.observations,
                        &batch.actions,
                        &batch.old_mean,
                        &batch.old_std,
                        &batch.old_log,
                        &batch.old_values,
                        &batch.advantages,
                        &batch.returns,
                    ],
                )?;
                actor.pass.forward(actor_ops, blas, stream)?;
                critic.pass.forward(critic_ops, blas, stream)?;
                batch.loss_gradients(actor, critic, rev, stream)?;
                critic.backward(critic_ops, blas, rev, stream)?;
                actor.backward(actor_ops, blas, rev, stream)?;
                actor.step(rev, stream, &batch.corrections)?;
                critic.step(rev, stream, &batch.corrections)
            },
        )
    }
}
