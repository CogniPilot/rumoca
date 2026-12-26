// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A single minibatch graph reused for every epoch, with a shared KL schedule.

mod timing;
pub(super) use timing::Timing;

use super::{
    Blas, Buffer, CudaGraphSection, EPOCHS, MINIBATCHES, Operators, Result, STEPS,
    environment::{Bridge, Environment},
    launch,
    network::{Network, Reverse},
    rollout::{ACTIONS, Rollout},
    update_checks::UpdateChecks,
};
use rumoca_exec_cuda::{CUfunction, CUmodule, CUstream, CudaDriver, CudaGraph};
use std::path::Path;

struct Batch<'a> {
    actions: Buffer<'a>,
    old_mean: Buffer<'a>,
    old_std: Buffer<'a>,
    old_log: Buffer<'a>,
    advantages: Buffer<'a>,
    old_values: Buffer<'a>,
    returns: Buffer<'a>,
    grad_scale: Buffer<'a>,
    kl: Buffer<'a>,
    mean: Buffer<'a>,
    rate: Buffer<'a>,
    corrections: Buffer<'a>,
    steps: Buffer<'a>,
    policy: CUfunction,
    value: CUfunction,
    mean_kl: CUfunction,
    schedule: CUfunction,
}

impl<'a> Batch<'a> {
    fn new(driver: &'a CudaDriver, grad: CUmodule, sched: CUmodule, rows: u32) -> Result<Self> {
        let tensor = |cols| Buffer::matrix(driver, rows, cols);
        let rate = Buffer::matrix(driver, 1, 2)?;
        let steps = Buffer::matrix(driver, 1, 1)?;
        let batch = Self {
            actions: tensor(ACTIONS)?,
            old_mean: tensor(ACTIONS)?,
            old_std: tensor(ACTIONS)?,
            old_log: tensor(1)?,
            advantages: tensor(1)?,
            old_values: tensor(1)?,
            returns: tensor(1)?,
            grad_scale: tensor(ACTIONS)?,
            kl: tensor(1)?,
            mean: Buffer::matrix(driver, 1, 1)?,
            rate,
            corrections: Buffer::matrix(driver, 1, 2)?,
            steps,
            policy: driver.get_function(grad, "mlp_actor_grad")?,
            value: driver.get_function(grad, "mlp_value_grad")?,
            mean_kl: driver.get_function(grad, "mlp_mean_kl")?,
            schedule: driver.get_function(sched, "mlp_schedule")?,
        };
        batch.reset()?;
        Ok(batch)
    }

    fn reset(&self) -> Result<()> {
        let driver = self.rate.driver;
        driver.copy_h2d(self.rate.data, &[0.001f64])?;
        driver.copy_bytes_h2d(self.steps.data, &0u32.to_le_bytes())?;
        Ok(())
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
        let driver = self.kl.driver;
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
                &self.kl,
            ],
            &[rows],
        )?;
        rev.sum_columns(stream, &self.grad_scale, actor.scale_gradient())?;
        launch(
            driver,
            self.mean_kl,
            stream,
            1,
            32,
            &[&self.kl, &self.mean],
            &[rows],
        )?;
        launch(
            driver,
            self.schedule,
            stream,
            1,
            1,
            &[&self.mean, &self.rate, &self.corrections, &self.steps],
            &[],
        )?;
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
            ],
            &[rows],
        )
    }
}

pub(super) fn verify_update(
    ops: &Operators<'_>,
    blas: &Blas<'_>,
    [gradient, schedule, returns]: [CUmodule; 3],
    capture: &Path,
    worlds: usize,
    environment: Option<&mut dyn Environment>,
) -> Result<()> {
    let driver = ops.driver;
    let dir = capture.join("rollout");
    let rollout = Rollout::new(
        driver,
        gradient,
        returns,
        capture,
        worlds.try_into()?,
        environment.is_some(),
    )?;
    let bridge = environment
        .map(|env| Bridge::start(env, driver, gradient, &rollout))
        .transpose()?;
    let rows = rollout.rows;
    let rev = Reverse::new(driver, gradient)?;
    let batch = Batch::new(driver, gradient, schedule, rows)?;
    let mut actor = Network::start(
        ops,
        blas,
        &rev,
        &capture.join("actor"),
        &rollout,
        ACTIONS,
        bridge,
    )?;
    let mut critic = Network::start(ops, blas, &rev, &capture.join("critic"), &rollout, 1, None)?;
    rollout.prepare(&dir)?;
    let mut checks = UpdateChecks::default();
    let graph = batch_graph(ops, blas, &rev, &rollout, &batch, &actor, &critic)?;
    for i in 0..EPOCHS * MINIBATCHES {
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
    rollout.finish(&dir, &actor.pass, &critic.pass)?;
    actor.finish(worlds, ACTIONS)?;
    critic.finish(worlds, 1)?;
    checks.finish(worlds)
}

fn batch_graph<'d>(
    ops: &Operators<'d>,
    blas: &Blas<'_>,
    rev: &Reverse,
    rollout: &Rollout<'_>,
    batch: &Batch<'_>,
    actor: &Network<'_>,
    critic: &Network<'_>,
) -> Result<CudaGraph<'d>> {
    // The graph retains fixed device addresses. All parameters, moments and
    // schedule state stay live until the last synchronized invocation.
    unsafe {
        ops.driver.build_graph_with_capture(
            &[CudaGraphSection::Capture],
            |_, stream| -> Result<()> {
                rollout.gather(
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
                actor.pass.forward(ops, blas, stream)?;
                critic.pass.forward(ops, blas, stream)?;
                batch.loss_gradients(actor, critic, rev, stream)?;
                critic.backward(ops, blas, rev, stream)?;
                actor.backward(ops, blas, rev, stream)?;
                actor.step(rev, stream, &batch.corrections)?;
                critic.step(rev, stream, &batch.corrections)
            },
        )
    }
}
