// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Repeat from a common checkpoint. The live sampler carries physics and
//! optimizer state across all updates within each measured sample.

use super::{
    super::{INPUTS, Pass, sampling::Sampler, verify::Checks},
    ACTIONS, Batch, Blas, Bridge, Buffer, CUmodule, CUstream, CudaGraph, CudaGraphSection, EPOCHS,
    Environment, Inputs, MINIBATCHES, Network, Operators, Result, Reverse, Rollout, STEPS,
    batch_graph,
};
use std::{
    fs,
    path::{Path, PathBuf},
    time::Instant,
};

pub(in super::super) struct Timing {
    pub(in super::super) samples: u32,
    pub(in super::super) worlds: usize,
    pub(in super::super) atomic: bool,
    pub(in super::super) record_live: Option<PathBuf>,
    pub(in super::super) sampling: Option<Sampler>,
}

#[derive(Default)]
struct Metrics {
    reward: f64,
    falls: usize,
    flagged_worlds: usize,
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

pub(super) struct Model<'d> {
    inference: CudaGraph<'d>,
    pub(super) pass: Pass<'d>,
    pub(super) training: Network<'d>,
}

impl<'d> Model<'d> {
    pub(super) fn new(
        ops: &Operators<'d>,
        blas: &Blas<'_>,
        rev: &Reverse,
        rollout: &Rollout<'_>,
        outputs: u32,
    ) -> Result<Self> {
        let mut widths = INPUTS;
        widths[0] = if outputs == 1 {
            rollout.layout.critic
        } else {
            rollout.layout.actor
        };
        let pass = Pass::with_inputs(ops.driver, rollout.worlds, widths, outputs)?;
        let scale = (outputs == rollout.layout.actions)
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
        self.infer(rollout, step)
    }

    pub(super) fn infer(&self, rollout: &Rollout<'_>, step: usize) -> Result<()> {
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
    fn reset(&mut self, initial: &[PathBuf; 2]) -> Result<()> {
        self.actor.training.reset(&initial[0])?;
        self.critic.training.reset(&initial[1])?;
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
    fn check_learner(
        &mut self,
        sampler: &Sampler,
        capture: &Path,
        root: &Path,
        initial: &[PathBuf; 2],
    ) -> Result<()> {
        self.reset(initial)?;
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

    fn record_live(&self, root: &Path, count: u32, losses: [f64; 3]) -> Result<()> {
        self.check_steps(count)?;
        let dir = root.join(format!("update-{count:03}"));
        self.rollout.record_live(root, &dir)?;
        for (name, model) in [("actor", &self.actor), ("critic", &self.critic)] {
            let path = dir.join(name);
            fs::create_dir(&path)?;
            self.batch.rate.record(&path, "lr", false)?;
            model.training.record_live(&path)?;
        }
        fs::write(
            dir.join("losses.bin"),
            losses.map(f64::to_le_bytes).as_flattened(),
        )?;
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

    fn audit_live(&mut self, initial: &[PathBuf; 2], count: u32) -> Result<(f32, usize)> {
        let flagged_worlds = self.bridge.audit(true)?;
        self.check_steps(count)?;
        self.rollout.audit_finite(true)?;
        let mut changed = 0.0_f32;
        for (dir, model) in initial.iter().zip([&self.actor, &self.critic]) {
            changed = changed.max(model.training.audit_finite(dir)?);
            model
                .pass
                .normalizer
                .audit(self.rollout.worlds * STEPS as u32 * count)?;
        }
        Ok((changed, flagged_worlds))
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
    fn initial_policy(&self, capture: &Path) -> [PathBuf; 2] {
        if let Some(root) = self.sampling.as_ref().and_then(Sampler::initial_weights) {
            [root.join("actor"), root.join("critic")]
        } else {
            [capture.join("actor/000"), capture.join("critic/000")]
        }
    }

    fn sample(
        &self,
        update: &mut Update<'_, '_>,
        capture: &Path,
        warmup: bool,
    ) -> Result<(f64, f32, Metrics)> {
        let initial = self.initial_policy(capture);
        update.reset(&initial)?;
        if warmup && let Some(root) = &self.record_live {
            for (name, model) in [("actor", &update.actor), ("critic", &update.critic)] {
                let path = root.join("initial").join(name);
                fs::create_dir_all(&path)?;
                model.training.record_initial(&path)?;
            }
        }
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
            if warmup && let Some(root) = &self.record_live {
                // A live physics trace can write tick frames before the PPO update.
                fs::create_dir(root.join(format!("update-{:03}", i + 1)))?;
            }
            sampler.fill(&update.rollout, i)?;
            update.execute(Some(&mut metrics))?;
            if warmup {
                sampler.check(&update.rollout, i, capture, self.atomic)?;
            }
            if warmup && let Some(root) = &self.record_live {
                update.record_live(root, i + 1, metrics.losses)?;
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
        let (change, flagged_worlds) = update.audit_live(&initial, sampler.updates)?;
        metrics.flagged_worlds = flagged_worlds;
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
        let batch = Batch::new(driver, grad, sched, rollout.rows, ACTIONS)?;
        let actor = Model::new(ops, blas, &rev, &rollout, ACTIONS)?;
        let critic = Model::new(ops, blas, &rev, &rollout, 1)?;
        let minibatch = batch_graph(
            [ops; 2],
            blas,
            &rev,
            &rollout.source(),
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
            update.check_learner(sampler, capture, root, &self.initial_policy(capture))?;
        }
        if let Some(root) = &self.record_live {
            let sampler = self
                .sampling
                .as_ref()
                .filter(|s| s.records_own_trajectory() || s.learner_inputs().is_some())
                .ok_or("recording requires live sampling or a complete learner witness")?;
            fs::create_dir_all(root.parent().ok_or("missing live directory")?)?;
            fs::create_dir(root)?;
            self.sample(&mut update, capture, true)?;
            fs::write(
                root.join("worlds.bin"),
                u32::try_from(self.worlds)?.to_le_bytes(),
            )?;
            fs::write(root.join("deterministic.bin"), [u8::from(!self.atomic)])?;
            fs::write(root.join("updates.bin"), sampler.updates.to_le_bytes())?;
            println!("Recorded live PPO at {}. Timing disabled.", root.display());
            return Ok(());
        }
        let mut measured = Vec::new();
        for index in 0..=self.samples {
            let sample = self.sample(&mut update, capture, index == 0)?;
            if index > 0 {
                measured.push(sample);
            }
        }
        self.report(measured)
    }

    fn report(&self, measured: Vec<(f64, f32, Metrics)>) -> Result<()> {
        let mut samples = Vec::with_capacity(measured.len());
        let mut totals = Metrics::default();
        let mut delta = 0.0_f32;
        for (seconds, change, metrics) in &measured {
            samples.push(*seconds);
            delta = delta.max(*change);
            totals.falls += metrics.falls;
            totals.reward += metrics.reward;
            totals.losses = metrics.losses;
        }
        if samples.is_empty() || samples.iter().any(|v| !v.is_finite() || *v <= 0.0) {
            return Err("missing or invalid MJLab update samples".into());
        }
        let mode = if self.atomic {
            "nondeterministic"
        } else {
            "deterministic"
        };
        // Emit only completed live samples, in acquisition order, after all measurements.
        if let Some(sampler) = &self.sampling {
            let worlds = self.worlds;
            let updates = sampler.updates;
            let transitions = worlds * STEPS * updates as usize;
            for (index, (elapsed, change, metrics)) in measured.iter().enumerate() {
                let sample = index + 1;
                let reward = metrics.reward / transitions as f64;
                let falls = metrics.falls;
                let flags = metrics.flagged_worlds;
                println!(
                    "rumoca_mjlab_sample mode={mode} worlds={worlds} updates={updates} sample={sample} transitions={transitions} wall_seconds={elapsed:.9} warmup_updates={updates} mean_reward={reward:.12} falls={falls} max_change={change:e} worlds_with_iteration_flags={flags}"
                );
            }
        }
        samples.sort_by(f64::total_cmp);
        let n = samples.len();
        let seconds = (samples[(n - 1) / 2] + samples[n / 2]) * 0.5;
        if let Some(sampler) = &self.sampling {
            let updates = f64::from(sampler.updates);
            let transitions = (self.worlds * STEPS) as f64 * updates;
            println!(
                "Final sample [value, surrogate, entropy] {:?}",
                totals.losses
            );
            println!(
                "Native MJLab {mode} reductions, {} worlds, {} continuous updates, {n} warmed samples, median {:.3} ms/update ({:.3}–{:.3}), {:.2} transitions/s, mean reward {:.9}, {} falls over {n} samples, max weight change {delta:e}",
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
            "Native MJLab {mode} reductions, {} worlds, {} decisions, {} PPO minibatches, {n} warmed samples, median {:.3} ms ({:.3}–{:.3}), {:.2} transitions/s, max parameter or moment delta {delta:e}",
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
