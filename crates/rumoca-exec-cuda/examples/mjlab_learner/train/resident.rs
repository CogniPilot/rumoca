// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Native RSL-RL 5.0.1 adapter. The plant exchanges only CUDA tensor addresses
//! with the policy, on the driver's default stream. The rollout, optimizer and
//! running normalization state all persist between decisions.

mod checkpoint;
pub(crate) mod replay;
#[cfg(test)]
mod tests;

use super::super::{Libraries, MAX_LIVE_WORLDS, linear::WORKSPACE, sampling::Sampler};
use super::{
    BATCHES, Batch, Blas, Buffer, CUfunction, CUstream, CudaDriver, CudaGraph, Layout, Result,
    Reverse, Rollout, STEPS, batch_graph, launch, timing::Model,
};
use rumoca_exec_cuda::CUdeviceptr;
use std::path::PathBuf;

#[derive(Clone)]
pub(crate) struct Config {
    pub(crate) build: PathBuf,
    pub(crate) cublas_lt: PathBuf,
    /// Initial model parameters in actor/000 and critic/000 or a saved learner.
    pub(crate) weights: PathBuf,
    pub(crate) worlds: u32,
    pub(crate) actor_inputs: u32,
    pub(crate) critic_inputs: u32,
    pub(crate) actions: u32,
    pub(crate) seed: u32,
    pub(crate) offset: u32,
}

impl Config {
    fn layout(&self) -> Result<Layout> {
        if !(1..=MAX_LIVE_WORLDS).contains(&self.worlds) || !self.offset.is_multiple_of(4) {
            return Err("invalid PPO rollout width or Philox offset".into());
        }
        Layout::new(self.actor_inputs, self.critic_inputs, self.actions)
    }
}

/// Contiguous FP32 rows, one per world. Read the raw sampled action, then
/// write every other port before process(). Supply the reset observations for
/// terminated worlds and binary done and timeout flags, including zeros.
pub(crate) struct Step {
    pub(crate) action: CUdeviceptr,
    pub(crate) actor_next: CUdeviceptr,
    pub(crate) critic_next: CUdeviceptr,
    pub(crate) reward: CUdeviceptr,
    pub(crate) done: CUdeviceptr,
    pub(crate) timeout: CUdeviceptr,
}

#[derive(Debug, serde::Serialize)]
pub(crate) struct Report {
    pub(crate) update: u32,
    pub(crate) mean_reward: f64,
    pub(crate) terminations: u32,
    pub(crate) value: f64,
    pub(crate) surrogate: f64,
    pub(crate) entropy: f64,
    pub(crate) learning_rate: f64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Phase {
    Idle,
    Ready(usize),
    Awaiting(usize),
    Failed,
}

impl Phase {
    fn poll(self) -> Result<usize> {
        match self {
            Self::Ready(i) if i < STEPS => Ok(i),
            _ => Err("expected an unfinished rollout with no pending plant step".into()),
        }
    }

    fn pending(self) -> Result<usize> {
        match self {
            Self::Awaiting(i) => Ok(i),
            _ => Err("expected a sampled action before processing plant outputs".into()),
        }
    }
}

pub(crate) struct Learner<'d> {
    // Drop all three graphs before releasing their fixed workspace and code.
    minibatch: CudaGraph<'d>,
    actor: Model<'d>,
    critic: Model<'d>,
    batch: Batch<'d>,
    rollout: Rollout<'d>,
    _scratch: Buffer<'d>,
    _libraries: Libraries,
    sampler: Sampler,
    timeout: CUfunction,
    flags: Buffer<'d>,
    raw: Buffer<'d>,
    sums: CUfunction,
    totals: Buffer<'d>,
    phase: Phase,
    updates: u32,
    seed: u32,
    offset: u32,
}

impl Drop for Learner<'_> {
    fn drop(&mut self) {
        let _ = self.raw.driver.synchronize();
    }
}

impl<'d> Learner<'d> {
    pub(crate) fn new(driver: &'d CudaDriver, config: Config) -> Result<Self> {
        let layout = config.layout()?;
        let worlds = config.worlds;
        let [gradient, schedule, returns] = layout.modules(driver, &config.build)?;
        let (a, c) = layout.operators(driver, &config.build)?;
        let c = c.ok_or("expected separate critic operators")?;
        let libraries = Libraries::open(&config.cublas_lt)?;
        let scratch = Buffer::matrix(driver, 1, (WORKSPACE / 4).try_into()?)?;
        let blas = Blas::new(&libraries, scratch.data)?;
        let rev = Reverse::new(driver, gradient)?;
        let rollout = Rollout::allocate(driver, gradient, returns, worlds, layout)?;
        let batch = Batch::new(driver, gradient, schedule, rollout.rows, layout.actions)?;
        let actor = Model::new(&a, &blas, &rev, &rollout, layout.actions)?;
        let critic = Model::new(&c, &blas, &rev, &rollout, 1)?;
        let minibatch = batch_graph(
            [&a, &c],
            &blas,
            &rev,
            &rollout.source(),
            &batch,
            &actor.training,
            &critic.training,
        )?;
        // All operations have been captured. Replay retains only CUDA code,
        // tensor addresses and our explicit cuBLAS workspace.
        drop(blas);
        let mut learner = Self {
            minibatch,
            actor,
            critic,
            batch,
            rollout,
            _scratch: scratch,
            _libraries: libraries,
            sampler: Sampler::native(driver, &config.build, worlds, layout.actions, config.seed)?,
            timeout: driver.get_function(returns, "mlp_timeout")?,
            flags: Buffer::matrix(driver, worlds, 1)?,
            raw: Buffer::matrix(driver, worlds, STEPS as u32)?,
            sums: driver.get_function(gradient, "mlp_rollout_sums")?,
            totals: Buffer::matrix(driver, 2, 1)?,
            phase: Phase::Idle,
            updates: 0,
            seed: config.seed,
            offset: config.offset,
        };
        learner.initialize(&config.weights)?;
        driver.synchronize()?;
        Ok(learner)
    }

    /// Write the initial actor and critic observations before the first begin().
    /// Later updates carry forward the preceding final observations.
    pub(crate) fn initial(&self) -> (CUdeviceptr, CUdeviceptr) {
        let history = &self.rollout.observations;
        let critic = self.rollout.privileged.as_ref().unwrap_or(history);
        (history.data, critic.data)
    }

    /// Optional common random numbers for comparisons. Between begin() and the
    /// first act(), supply [24, worlds, actions] standard normals and a single
    /// [24 * worlds] zero-based u32 permutation. Default draws are device Philox.
    pub(crate) fn draws(&self) -> (CUdeviceptr, CUdeviceptr) {
        (self.rollout.noise.data, self.rollout.permutation.data)
    }

    pub(crate) fn validate_budget(&self, additional: u32) -> Result<u32> {
        let remaining = self.sampler.remaining_updates(self.offset);
        if additional > remaining {
            return Err(format!(
                "PPO sampler supports {remaining} more updates at this batch size"
            )
            .into());
        }
        self.updates
            .checked_add(additional)
            .ok_or_else(|| "PPO update overflow".into())
    }

    pub(crate) fn begin(&mut self) -> Result<()> {
        if self.phase != Phase::Idle {
            return Err("cannot begin another PPO rollout".into());
        }
        self.phase = Phase::Failed;
        self.offset = self.sampler.draw(&self.rollout, self.offset)?;
        self.feed(0)?;
        self.phase = Phase::Ready(0);
        Ok(())
    }

    fn feed(&self, step: usize) -> Result<()> {
        self.rollout.feed(&self.actor.pass, step)?;
        self.rollout.feed(&self.critic.pass, step)
    }

    pub(crate) fn act(&mut self) -> Result<Step> {
        let step = self.phase.poll()?;
        self.phase = Phase::Failed;
        let r = &self.rollout;
        self.actor.infer(r, step)?;
        self.critic.infer(r, step)?;
        let (actor, critic) = self.initial();
        let stride = 4 * u64::from(r.worlds);
        let current = step as u64 * stride;
        let next = current + stride;
        self.phase = Phase::Awaiting(step);
        Ok(Step {
            action: r.actions.data + current * u64::from(r.layout.actions),
            actor_next: actor + next * u64::from(r.layout.actor),
            critic_next: critic + next * u64::from(r.layout.critic),
            reward: self.raw.data + current,
            done: r.dones.data + current,
            timeout: self.flags.data,
        })
    }

    pub(crate) fn process(&mut self) -> Result<()> {
        let step = self.phase.pending()?;
        self.phase = Phase::Failed;
        let r = &self.rollout;
        // Both running statistics incorporate every post-step observation,
        // including the last one. A time limit uses the pre-step value.
        self.feed(step + 1)?;
        launch(
            self.raw.driver,
            self.timeout,
            CUstream::null(),
            r.worlds.div_ceil(128),
            128,
            &[&self.raw, &r.dones, &self.flags, &r.values, &r.rewards],
            &[r.worlds, step.try_into()?],
        )?;
        self.phase = Phase::Ready(step + 1);
        Ok(())
    }

    pub(crate) fn update(&mut self) -> Result<Report> {
        if self.phase != Phase::Ready(STEPS) {
            return Err("expected all 24 post-step transitions before PPO update".into());
        }
        self.phase = Phase::Failed;
        let r = &self.rollout;
        let driver = self.raw.driver;
        let count = u32::try_from(self.raw.count)?;
        let update = self.updates.checked_add(1).ok_or("PPO update overflow")?;
        let steps = update
            .checked_mul(BATCHES as u32)
            .ok_or("PPO step overflow")?;
        self.critic.infer(r, STEPS)?;
        r.estimate()?;
        launch(
            driver,
            self.sums,
            CUstream::null(),
            2,
            512,
            &[&self.raw, &r.dones, &self.totals],
            &[count],
        )?;
        for _ in 0..BATCHES {
            // SAFETY: the learner owns every graph allocation and the default
            // stream orders the optimizer after the complete rollout.
            unsafe { self.minibatch.enqueue(CUstream::null())? };
        }
        r.advance()?;
        driver.synchronize()?;
        let [learning_rate, value, surrogate, entropy] = self.batch.metrics(steps)?;
        let mut totals = [0.0f32; 2];
        driver.copy_d2h(&mut totals, self.totals.data)?;
        let [reward, terminations] = totals;
        if !reward.is_finite()
            || terminations.fract() != 0.0
            || !(0.0..=count as f32).contains(&terminations)
        {
            return Err("invalid PPO rollout statistics".into());
        }
        self.updates = update;
        self.phase = Phase::Idle;
        Ok(Report {
            update,
            mean_reward: f64::from(reward) / f64::from(count),
            terminations: terminations as u32,
            value,
            surrogate,
            entropy,
            learning_rate,
        })
    }
}
