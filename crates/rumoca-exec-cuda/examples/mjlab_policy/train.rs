// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A single minibatch graph reused for every epoch, with a shared KL schedule.

use super::{
    Blas, Buffer, CudaGraphSection, EPOCHS, MINIBATCHES, Operators, Result, STEPS, launch,
    network::{Network, Reverse},
    update_checks::UpdateChecks,
};
use rumoca_exec_cuda::{CUfunction, CUmodule, CUstream, CudaDriver};
use std::path::Path;

const ACTIONS: u32 = 29;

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
        driver.copy_h2d(rate.data, &[0.001f64])?;
        driver.copy_h2d(steps.data, &[0.0f32])?;
        Ok(Self {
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
        })
    }

    fn load(&self, dir: &Path) -> Result<()> {
        self.actions.load(dir, "actions")?;
        self.old_mean.load(dir, "old_mean")?;
        self.old_std.load(dir, "old_std")?;
        self.old_log.load(dir, "old_log_prob")?;
        self.advantages.load(dir, "advantages")?;
        self.old_values.load(dir, "old_values")?;
        self.returns.load(dir, "returns")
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
    gradient: CUmodule,
    schedule: CUmodule,
    capture: &Path,
    worlds: usize,
) -> Result<()> {
    let driver = ops.driver;
    let rows = u32::try_from(worlds * STEPS / MINIBATCHES)?;
    let rev = Reverse::new(driver, gradient)?;
    let batch = Batch::new(driver, gradient, schedule, rows)?;
    let mut actor = Network::start(
        ops,
        blas,
        &rev,
        &capture.join("actor"),
        worlds.try_into()?,
        rows,
        ACTIONS,
    )?;
    let mut critic = Network::start(
        ops,
        blas,
        &rev,
        &capture.join("critic"),
        worlds.try_into()?,
        rows,
        1,
    )?;
    let mut checks = UpdateChecks::default();
    // The graph retains fixed device addresses. All parameters, moments and
    // schedule state stay live until the last synchronized invocation.
    let graph = unsafe {
        driver.build_graph_with_capture(
            &[CudaGraphSection::Capture],
            |_, stream| -> Result<()> {
                actor.pass.forward(ops, blas, stream)?;
                critic.pass.forward(ops, blas, stream)?;
                batch.loss_gradients(&actor, &critic, &rev, stream)?;
                critic.backward(ops, blas, &rev, stream)?;
                actor.backward(ops, blas, &rev, stream)?;
                actor.step(&rev, stream, &batch.corrections)?;
                critic.step(&rev, stream, &batch.corrections)
            },
        )?
    };
    for i in 0..EPOCHS * MINIBATCHES {
        let a = capture.join(format!("actor/{:03}", STEPS + i));
        let c = capture.join(format!("critic/{:03}", STEPS + i + 1));
        batch.load(&a)?;
        actor.pass.observations.load(&a, "input")?;
        critic.pass.observations.load(&c, "input")?;
        unsafe {
            graph.enqueue(CUstream::null())?;
        }
        driver.synchronize()?;
        checks.rate(&a, &batch.rate)?;
        checks.rate(&c, &batch.rate)?;
        actor.compare(&a, &mut checks)?;
        critic.compare(&c, &mut checks)?;
    }
    drop(graph);
    actor.finish(worlds, ACTIONS)?;
    critic.finish(worlds, 1)?;
    checks.finish(worlds)
}
