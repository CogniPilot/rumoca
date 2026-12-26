// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Repeated first updates with one reset, fixed noise and the same permutation.
//! Only simulation and learner submissions through the final sync are timed.

use super::{
    super::{Pass, verify::Checks},
    ACTIONS, Batch, Blas, Bridge, Buffer, CUmodule, CUstream, CudaGraph, CudaGraphSection, EPOCHS,
    Environment, MINIBATCHES, Network, Operators, Result, Reverse, Rollout, STEPS, batch_graph,
};
use std::{path::Path, time::Instant};

pub(in super::super) struct Timing {
    pub(in super::super) samples: u32,
    pub(in super::super) worlds: usize,
    pub(in super::super) atomic: bool,
}

struct Model<'d> {
    inference: CudaGraph<'d>,
    pass: Pass<'d>,
    training: Network<'d>,
}

impl<'d> Model<'d> {
    fn new(
        ops: &Operators<'d>,
        blas: &Blas<'_>,
        rev: &Reverse,
        rollout: &Rollout<'_>,
        outputs: u32,
    ) -> Result<Self> {
        let pass = Pass::new(ops.driver, rollout.worlds, outputs)?;
        let scale = (outputs == ACTIONS)
            .then(|| Buffer::matrix(ops.driver, 1, outputs))
            .transpose()?;
        // Both views share parameters and normalization state. The activations
        // have different shapes and both stay allocated for every replay.
        let training =
            Network::training(pass.with_rows(rollout.rows)?, scale, rev, Checks::default())?;
        let inference = unsafe {
            ops.driver
                .build_graph_with_capture(&[CudaGraphSection::Capture], |_, s| {
                    pass.forward(ops, blas, s)
                })?
        };
        Ok(Self {
            inference,
            pass,
            training,
        })
    }

    fn predict(&self, rollout: &Rollout<'_>, step: usize) -> Result<()> {
        rollout.feed(&self.pass, step)?;
        // These graphs only reference this model, the operator modules and
        // the common workspace, which are all live on the same stream.
        unsafe {
            self.inference.enqueue(CUstream::null())?;
        }
        rollout.record(&self.pass, self.training.scale.as_ref(), step)
    }
}

struct Update<'d, 'e> {
    minibatch: CudaGraph<'d>,
    actor: Model<'d>,
    critic: Model<'d>,
    batch: Batch<'d>,
    rollout: Rollout<'d>,
    bridge: Bridge<'e>,
}

impl Update<'_, '_> {
    fn reset(&mut self, capture: &Path) -> Result<()> {
        self.actor.training.reset(&capture.join("actor/000"))?;
        self.critic.training.reset(&capture.join("critic/000"))?;
        let driver = self.batch.rate.driver;
        self.batch.reset()?;
        self.bridge.reset(&self.rollout)?;
        driver.synchronize()?;
        Ok(())
    }

    fn execute(&mut self) -> Result<()> {
        for step in 0..STEPS {
            self.actor.predict(&self.rollout, step)?;
            self.critic.predict(&self.rollout, step)?;
            self.bridge.step(&self.rollout, step)?;
        }
        self.critic.predict(&self.rollout, STEPS)?;
        self.rollout.estimate()?;
        for _ in 0..EPOCHS * MINIBATCHES {
            // No allocations referenced by the shared minibatch graph are
            // replaced or released until all of its replays complete.
            unsafe {
                self.minibatch.enqueue(CUstream::null())?;
            }
        }
        self.rollout
            .update_statistics(&self.actor.pass, &self.critic.pass)?;
        self.batch.rate.driver.synchronize()?;
        Ok(())
    }

    fn audit(&mut self, capture: &Path, atomic: bool) -> Result<f32> {
        self.bridge.audit(atomic)?;
        let driver = self.batch.steps.driver;
        let mut steps = [0u8; 4];
        driver.copy_bytes_d2h(&mut steps, self.batch.steps.data)?;
        let updates = EPOCHS * MINIBATCHES;
        if u32::from_le_bytes(steps) as usize != updates {
            return Err("incomplete timed PPO update".into());
        }
        let dir = capture.join("rollout");
        if atomic {
            self.rollout.audit_atomic()?;
            let mut rate = [0.0f64];
            driver.copy_d2h(&mut rate, self.batch.rate.data)?;
            if !rate[0].is_finite() || rate[0] <= 0.0 {
                return Err("invalid timed PPO learning rate".into());
            }
        } else {
            self.rollout.verify(&dir)?;
        }
        let mut delta = 0.0_f32;
        for (name, model, index) in [
            ("actor", &self.actor, STEPS + updates - 1),
            ("critic", &self.critic, STEPS + updates),
        ] {
            let path = capture.join(format!("{name}/{index:03}"));
            delta = delta.max(model.training.audit(&path, atomic)?);
            let rows = self.rollout.worlds * STEPS as u32;
            if atomic {
                model.pass.normalizer.audit(rows)?;
            } else {
                super::UpdateChecks::default().rate(&path, &self.batch.rate)?;
                model.pass.normalizer.verify(&dir, name, rows)?;
            }
        }
        Ok(delta)
    }
}

impl Timing {
    pub(in super::super) fn run(
        self,
        ops: &Operators<'_>,
        blas: &Blas<'_>,
        [grad, sched, returns]: [CUmodule; 3],
        capture: &Path,
        task: &mut dyn Environment,
    ) -> Result<()> {
        let driver = ops.driver;
        let rollout = Rollout::new(
            driver,
            grad,
            returns,
            capture,
            self.worlds.try_into()?,
            true,
        )?;
        let bridge = Bridge::start(task, driver, grad, &rollout)?;
        let rev = Reverse::new(driver, grad)?;
        let batch = Batch::new(driver, grad, sched, rollout.rows)?;
        let actor = Model::new(ops, blas, &rev, &rollout, ACTIONS)?;
        let critic = Model::new(ops, blas, &rev, &rollout, 1)?;
        let minibatch = batch_graph(
            ops,
            blas,
            &rev,
            &rollout,
            &batch,
            &actor.training,
            &critic.training,
        )?;
        let mut update = Update {
            minibatch,
            actor,
            critic,
            batch,
            rollout,
            bridge,
        };
        let mut times = Vec::new();
        let mut delta = 0.0_f32;
        for index in 0..=self.samples {
            update.reset(capture)?;
            let start = Instant::now();
            update.execute()?;
            let seconds = start.elapsed().as_secs_f64();
            delta = delta.max(update.audit(capture, self.atomic)?);
            if index > 0 {
                times.push(seconds);
            }
        }
        self.report(times, delta)
    }

    fn report(&self, mut samples: Vec<f64>, delta: f32) -> Result<()> {
        if samples.is_empty() || samples.iter().any(|v| !v.is_finite() || *v <= 0.0) {
            return Err("missing or invalid MJLab update samples".into());
        }
        samples.sort_by(f64::total_cmp);
        let n = samples.len();
        let seconds = (samples[(n - 1) / 2] + samples[n / 2]) * 0.5;
        let mode = if self.atomic { "atomic" } else { "ordered" };
        println!(
            "Native MJLab {mode}, {} worlds, {} decisions, {} PPO minibatches, {n} warmed samples, median {:.3} ms ({:.3}–{:.3}), {:.2} transitions/s, max parameter or moment delta {delta:e}",
            self.worlds,
            STEPS,
            EPOCHS * MINIBATCHES,
            seconds * 1e3,
            samples[0] * 1e3,
            samples[n - 1] * 1e3,
            (self.worlds * STEPS) as f64 / seconds
        );
        Ok(())
    }
}
