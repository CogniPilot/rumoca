// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Repeat from a common checkpoint. The live sampler carries physics and
//! optimizer state across all updates within each measured sample.

use super::{
    super::{Pass, sampling::Sampler, verify::Checks},
    ACTIONS, Batch, Blas, Bridge, Buffer, CUmodule, CUstream, CudaGraph, CudaGraphSection, EPOCHS,
    Environment, Inputs, MINIBATCHES, Network, Operators, Result, Reverse, Rollout, STEPS,
    batch_graph,
};
use std::{fs, path::Path, time::Instant};

pub(in super::super) struct Timing {
    pub(in super::super) samples: u32,
    pub(in super::super) worlds: usize,
    pub(in super::super) atomic: bool,
    pub(in super::super) sampling: Option<Sampler>,
}

#[derive(Default)]
struct Metrics {
    reward: f64,
    falls: usize,
    losses: [f64; 3],
}

impl Metrics {
    fn collect(&mut self, rollout: &Rollout<'_>) -> Result<()> {
        // Match the reference rollout boundary synchronization. Fetch the
        // compact task metrics once per update, never between physics ticks.
        let driver = rollout.rewards.driver;
        driver.synchronize()?;
        let mut data = vec![0.0f32; rollout.rewards.count];
        driver.copy_d2h(&mut data, rollout.rewards.data)?;
        self.reward += data.iter().copied().map(f64::from).sum::<f64>();
        driver.copy_d2h(&mut data, rollout.dones.data)?;
        if !self.reward.is_finite() || data.iter().any(|&v| v != 0.0 && v != 1.0) {
            return Err("invalid live MJLab rewards or terminations".into());
        }
        self.falls += data.iter().filter(|&&v| v == 1.0).count();
        Ok(())
    }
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

    fn execute(&mut self, metrics: Option<&mut Metrics>) -> Result<()> {
        for step in 0..STEPS {
            self.actor.predict(&self.rollout, step)?;
            self.critic.predict(&self.rollout, step)?;
            self.bridge.step(&self.rollout, step)?;
        }
        self.learn(metrics)
    }

    // This diagnostic runs before warmup. It exercises the same inference,
    // estimation and optimizer graphs as live training on MJLab's inputs.
    fn check_learner(&mut self, sampler: &Sampler, capture: &Path, root: &Path) -> Result<()> {
        self.reset(capture)?;
        for (name, model) in [("actor", &self.actor), ("critic", &self.critic)] {
            model
                .training
                .check_initial(&root.join("initial").join(name))?;
        }
        let mut metrics = Metrics::default();
        for i in 0..sampler.updates {
            let dir = sampler.restore_inputs(&self.rollout, i)?;
            for step in 0..STEPS {
                self.actor.predict(&self.rollout, step)?;
                self.critic.predict(&self.rollout, step)?;
            }
            self.learn(Some(&mut metrics))?;
            sampler.check(&self.rollout, i, capture, false)?;
            self.check_witness(&dir, i + 1, metrics.losses)?;
        }
        println!(
            "Recorded MJLab observations: {} learner updates exact, physics excluded",
            sampler.updates
        );
        Ok(())
    }

    fn learn(&self, mut metrics: Option<&mut Metrics>) -> Result<()> {
        self.critic.predict(&self.rollout, STEPS)?;
        self.rollout.estimate()?;
        if let Some(metrics) = &mut metrics {
            metrics.collect(&self.rollout)?;
        }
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
        if let Some(metrics) = metrics {
            metrics.losses = self.batch.loss_metrics()?;
        }
        Ok(())
    }

    fn check_witness(&self, dir: &Path, count: u32, losses: [f64; 3]) -> Result<()> {
        self.check_steps(count)?;
        self.rollout.verify_learning_inputs(dir)?;
        let rows = self.rollout.worlds * STEPS as u32 * count;
        for (name, model) in [("actor", &self.actor), ("critic", &self.critic)] {
            let path = dir.join(name);
            super::UpdateChecks::default().rate(&path, &self.batch.rate)?;
            model.pass.normalizer.verify(dir, name, rows)?;
            model.training.audit(&path, false)?;
        }
        let expected = fs::read(dir.join("losses.bin"))?;
        if expected != losses.map(f64::to_le_bytes).as_flattened() {
            let reference: Vec<_> = expected
                .as_chunks::<8>()
                .0
                .iter()
                .copied()
                .map(f64::from_le_bytes)
                .collect();
            return Err(
                format!("update {count}: expected losses {reference:?}, got {losses:?}").into(),
            );
        }
        println!(
            "Update {count}: action samples, PPO inputs, loss metrics, normalizers, parameters, moments and LR exact"
        );
        Ok(())
    }

    fn check_steps(&self, count: u32) -> Result<()> {
        let driver = self.batch.steps.driver;
        let mut steps = [0u8; 4];
        driver.copy_bytes_d2h(&mut steps, self.batch.steps.data)?;
        if u32::from_le_bytes(steps) != count * (EPOCHS * MINIBATCHES) as u32 {
            return Err("incomplete timed PPO update".into());
        }
        let mut rate = [0.0f64];
        driver.copy_d2h(&mut rate, self.batch.rate.data)?;
        if !rate[0].is_finite() || rate[0] <= 0.0 {
            return Err("invalid timed PPO learning rate".into());
        }
        Ok(())
    }

    fn audit_live(&mut self, capture: &Path, count: u32) -> Result<f32> {
        self.bridge.audit(true)?;
        self.check_steps(count)?;
        self.rollout.audit_finite(true)?;
        let mut changed = 0.0_f32;
        for (name, model) in [("actor", &self.actor), ("critic", &self.critic)] {
            let dir = capture.join(name).join("000");
            changed = changed.max(model.training.audit_finite(&dir)?);
            model
                .pass
                .normalizer
                .audit(self.rollout.worlds * STEPS as u32 * count)?;
        }
        Ok(changed)
    }

    fn audit(&mut self, capture: &Path, atomic: bool) -> Result<f32> {
        self.bridge.audit(atomic)?;
        self.check_steps(1)?;
        let updates = EPOCHS * MINIBATCHES;
        let dir = capture.join("rollout");
        if atomic {
            self.rollout.audit_finite(false)?;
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
    fn sample(
        &self,
        update: &mut Update<'_, '_>,
        capture: &Path,
        warmup: bool,
    ) -> Result<(f64, f32, Metrics)> {
        update.reset(capture)?;
        let mut metrics = Metrics::default();
        let start = Instant::now();
        let Some(sampler) = &self.sampling else {
            update.execute(None)?;
            let seconds = start.elapsed().as_secs_f64();
            return Ok((seconds, update.audit(capture, self.atomic)?, metrics));
        };
        for i in 0..sampler.updates {
            if i > 0 {
                update.bridge.resume(&update.rollout)?;
            }
            let expected = if warmup {
                sampler.ordered_capture(i, self.atomic)
            } else {
                None
            };
            if let Some(dir) = &expected {
                update.bridge.check_rollout(dir)?;
            }
            sampler.fill(&update.rollout, i)?;
            update.execute(Some(&mut metrics))?;
            if warmup {
                sampler.check(&update.rollout, i, capture, self.atomic)?;
            }
            if warmup && sampler.seed_only && i + 1 < sampler.updates {
                update.rollout.audit_finite(true)?;
            }
            if let Some(dir) = expected {
                update.check_witness(&dir, i + 1, metrics.losses)?;
            }
        }
        let seconds = start.elapsed().as_secs_f64();
        if !warmup {
            sampler.check(&update.rollout, sampler.updates - 1, capture, self.atomic)?;
        }
        if let Some((dir, dones)) = sampler.final_capture(self.worlds, self.atomic) {
            update.bridge.check_final(&dir, dones)?;
            update.check_witness(&dir, sampler.updates, metrics.losses)?;
        }
        let change = update.audit_live(capture, sampler.updates)?;
        Ok((seconds, change, metrics))
    }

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
            match &self.sampling {
                Some(sampler) if sampler.seed_only => Inputs::Timing,
                Some(_) => Inputs::Live,
                None => Inputs::LiveWithFixedDraws,
            },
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
        if let Some(sampler) = &self.sampling
            && let Some(root) = sampler.learner_inputs()
        {
            update.check_learner(sampler, capture, root)?;
        }
        let mut times = Vec::new();
        let mut delta = 0.0_f32;
        let mut totals = Metrics::default();
        for index in 0..=self.samples {
            let (seconds, change, metrics) = self.sample(&mut update, capture, index == 0)?;
            delta = delta.max(change);
            if index > 0 {
                times.push(seconds);
                totals.falls += metrics.falls;
                totals.reward += metrics.reward;
                totals.losses = metrics.losses;
            }
        }
        self.report(times, delta, totals)
    }

    fn report(&self, mut samples: Vec<f64>, delta: f32, totals: Metrics) -> Result<()> {
        if samples.is_empty() || samples.iter().any(|v| !v.is_finite() || *v <= 0.0) {
            return Err("missing or invalid MJLab update samples".into());
        }
        samples.sort_by(f64::total_cmp);
        let n = samples.len();
        let seconds = (samples[(n - 1) / 2] + samples[n / 2]) * 0.5;
        let mode = if self.atomic {
            "nondeterministic reductions"
        } else {
            "deterministic reductions"
        };
        if let Some(sampler) = &self.sampling {
            let updates = f64::from(sampler.updates);
            let transitions = (self.worlds * STEPS) as f64 * updates;
            println!(
                "Final sample [value, surrogate, entropy] {:?}",
                totals.losses
            );
            println!(
                "Native MJLab {mode}, {} worlds, {} continuous updates, {n} warmed samples, median {:.3} ms/update ({:.3}–{:.3}), {:.2} transitions/s, mean reward {:.9}, {} falls over {n} samples, max weight change {delta:e}",
                self.worlds,
                sampler.updates,
                seconds * 1e3 / updates,
                samples[0] * 1e3 / updates,
                samples[n - 1] * 1e3 / updates,
                transitions / seconds,
                totals.reward / (n as f64 * transitions),
                totals.falls
            );
            return Ok(());
        }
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
