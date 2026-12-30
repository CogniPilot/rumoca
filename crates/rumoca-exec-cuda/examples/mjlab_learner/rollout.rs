// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Build rollout storage from the network outputs, the environment stream,
//! standard normal draws and a single permutation shared by all epochs.

mod standardize;

use super::{
    Buffer, Layout, MAX_LIVE_WORLDS, MINIBATCHES, Pass, Result, STEPS, launch,
    normalization::Statistics, verify,
};
use rumoca_exec_cuda::{CUfunction, CUmodule, CUstream, CudaDriver};
use standardize::Standardize;
use std::{fs, path::Path};

pub(super) const ACTIONS: u32 = 29;

pub(super) enum Inputs {
    Recorded,
    Split(Layout),
    LiveWithFixedDraws,
    Live,
    Timing,
}

pub(super) struct Rollout<'a> {
    pub(super) layout: Layout,
    pub(super) worlds: u32,
    pub(super) rows: u32,
    pub(super) permutation: Buffer<'a>,
    pub(super) shuffle_scratch: Option<[Buffer<'a>; 2]>,
    pub(super) noise: Buffer<'a>,
    pub(super) observations: Buffer<'a>,
    pub(super) privileged: Option<Buffer<'a>>,
    pub(super) rewards: Buffer<'a>,
    pub(super) dones: Buffer<'a>,
    pub(super) actions: Buffer<'a>,
    means: Buffer<'a>,
    deviations: Buffer<'a>,
    old_log: Buffer<'a>,
    pub(super) values: Buffer<'a>,
    returns: Buffer<'a>,
    raw: Buffer<'a>,
    advantages: Buffer<'a>,
    feed: CUfunction,
    record_action: CUfunction,
    record_value: CUfunction,
    gather: CUfunction,
    estimate: CUfunction,
    standardize: Standardize<'a>,
    stats: Statistics<'a>,
}

fn check_permutation(data: &[u8], count: usize) -> Result<()> {
    if data.len() != count * 4 {
        return Err("incorrect PPO permutation length".into());
    }
    let mut seen = vec![false; count];
    for word in data.as_chunks::<4>().0 {
        let i = u32::from_le_bytes(*word) as usize;
        if i >= count || seen[i] {
            return Err("expected a bijective PPO permutation".into());
        }
        seen[i] = true;
    }
    Ok(())
}

fn check_rollout_tensor(name: &str, data: &[f32], resets: bool) -> Result<()> {
    if let Some(i) = data.iter().position(|v| !v.is_finite()) {
        return Err(format!("nonfinite PPO rollout {name}[{i}]").into());
    }
    match name {
        "deviations" if data.iter().any(|&v| v <= 0.0) => {
            Err("invalid PPO action deviation".into())
        }
        "dones" if data.iter().any(|&v| v != 0.0 && (!resets || v != 1.0)) => {
            Err("unexpected termination in PPO rollout".into())
        }
        "noise"
            if data
                .as_chunks::<{ ACTIONS as usize }>()
                .0
                .iter()
                .any(|row| row.iter().all(|&v| v == 0.0)) =>
        {
            Err("missing PPO action draws".into())
        }
        _ => Ok(()),
    }
}

fn observations(
    history: &Buffer<'_>,
    capture: &Path,
    worlds: u32,
    layout: Layout,
    critic: bool,
) -> Result<()> {
    // Time T bootstraps the critic. The post-step normalizer also consumes
    // actor observation T, even though no action is sampled at that time.
    let width = if critic { layout.critic } else { layout.actor };
    let mut input = Vec::with_capacity(history.count);
    for step in 0..=STEPS {
        let (dir, name) = if critic || (step == STEPS && !layout.per_step()) {
            (capture.join(format!("critic/{step:03}")), "input")
        } else if step == STEPS {
            (capture.join("rollout"), "actor_final")
        } else {
            (capture.join(format!("actor/{step:03}")), "input")
        };
        input.extend(verify::load(&dir, name, (worlds * width) as usize)?);
    }
    if input.len() != history.count {
        return Err("inconsistent observation history".into());
    }
    history.driver.copy_h2d(history.data, &input)?;
    Ok(())
}

impl<'a> Rollout<'a> {
    pub(super) fn new(
        driver: &'a CudaDriver,
        grad: CUmodule,
        gae: CUmodule,
        capture: &Path,
        worlds: u32,
        inputs: Inputs,
    ) -> Result<Self> {
        let layout = match inputs {
            Inputs::Split(layout) if layout.per_step() && (4..=32).contains(&worlds) => layout,
            Inputs::Split(_) => return Err("expected a small per-step observation capture".into()),
            _ => Layout::SHARED,
        };
        let rollout = Self::allocate(driver, grad, gae, worlds, layout)?;
        let dir = capture.join("rollout");
        if !matches!(inputs, Inputs::Live | Inputs::Timing) {
            let bytes = fs::read(dir.join("permutation.bin"))?;
            check_permutation(&bytes, rollout.permutation.count)?;
            driver.copy_bytes_h2d(rollout.permutation.data, &bytes)?;
            rollout.noise.load(&dir, "noise")?;
        }
        let flags = if matches!(inputs, Inputs::Timing) {
            Vec::new()
        } else {
            verify::load(&dir, "dones", rollout.dones.count)?
        };
        if !flags.iter().all(|&v| v == 0.0 || v == 1.0) {
            return Err("expected binary termination flags".into());
        }
        if matches!(inputs, Inputs::Recorded | Inputs::Split(_)) {
            rollout.rewards.load(&dir, "rewards")?;
            driver.copy_h2d(rollout.dones.data, &flags)?;
            observations(&rollout.observations, capture, worlds, layout, false)?;
            if let Some(history) = &rollout.privileged {
                observations(history, capture, worlds, layout, true)?;
            }
        } else if flags.iter().any(|&v| v != 0.0) {
            return Err("live PPO check requires an uninterrupted rollout".into());
        }
        Ok(rollout)
    }

    pub(super) fn allocate(
        driver: &'a CudaDriver,
        grad: CUmodule,
        gae: CUmodule,
        worlds: u32,
        layout: Layout,
    ) -> Result<Self> {
        if !(1..=MAX_LIVE_WORLDS).contains(&worlds) {
            return Err("unsupported PPO rollout width".into());
        }
        let count = STEPS as u32 * worlds;
        let tensor = |width| Buffer::matrix(driver, count, width);
        let history = |width| Buffer::matrix(driver, count + worlds, width);
        let (record_value, shuffle_scratch) = if worlds > 32 {
            if driver
                .optional_global_u32(gae, "MlpReturnsWorldLimitV1")?
                .unwrap_or_default()
                < worlds
            {
                return Err("rebuild the scalable MJLab returns module".into());
            }
            ("mlp_record_value_grid", Some([tensor(2)?, tensor(2)?]))
        } else {
            ("mlp_record_value", None)
        };
        Ok(Self {
            layout,
            worlds,
            rows: count / MINIBATCHES as u32,
            permutation: tensor(1)?,
            shuffle_scratch,
            noise: tensor(layout.actions)?,
            rewards: tensor(1)?,
            dones: tensor(1)?,
            observations: history(layout.actor)?,
            privileged: layout
                .per_step()
                .then(|| history(layout.critic))
                .transpose()?,
            actions: tensor(layout.actions)?,
            means: tensor(layout.actions)?,
            deviations: tensor(layout.actions)?,
            old_log: tensor(1)?,
            values: Buffer::matrix(driver, count + worlds, 1)?,
            returns: tensor(1)?,
            raw: tensor(1)?,
            advantages: tensor(1)?,
            feed: driver.get_function(grad, "mlp_read_observation")?,
            record_action: driver.get_function(grad, "mlp_record_action")?,
            record_value: driver.get_function(grad, record_value)?,
            gather: driver.get_function(
                grad,
                if layout.per_step() {
                    "mlp_gather_split"
                } else {
                    "mlp_gather"
                },
            )?,
            estimate: driver.get_function(gae, "mlp_returns")?,
            standardize: Standardize::new(driver, gae, count)?,
            stats: Statistics::new(driver, gae, count, layout)?,
        })
    }

    pub(super) fn advance(&self) -> Result<()> {
        let copy = |history: &Buffer<'_>, width| {
            launch(
                history.driver,
                self.feed,
                CUstream::null(),
                self.worlds,
                width,
                &[history, history],
                &[STEPS as u32],
            )
        };
        copy(&self.observations, self.layout.actor)?;
        if let Some(history) = &self.privileged {
            copy(history, self.layout.critic)?;
        }
        Ok(())
    }

    pub(super) fn feed(&self, pass: &Pass<'_>, step: usize) -> Result<()> {
        let critic = pass.layers[3].bias.count == 1;
        let history = if critic {
            self.privileged.as_ref().unwrap_or(&self.observations)
        } else {
            &self.observations
        };
        let width = if critic {
            self.layout.critic
        } else {
            self.layout.actor
        };
        if step > STEPS || pass.rows != self.worlds || pass.widths[0] != width {
            return Err("invalid observation step".into());
        }
        launch(
            self.observations.driver,
            self.feed,
            CUstream::null(),
            self.worlds,
            width,
            &[history, &pass.observations],
            &[step.try_into()?],
        )?;
        if self.layout.per_step() && step > 0 {
            pass.normalizer
                .update(&self.stats, &pass.observations, self.worlds)?;
        }
        Ok(())
    }

    pub(super) fn record(
        &self,
        pass: &Pass<'_>,
        scale: Option<&Buffer<'_>>,
        step: usize,
    ) -> Result<()> {
        let driver = self.returns.driver;
        let head = &pass.layers[3].affine;
        let index = u32::try_from(step)?;
        if let Some(std) = scale {
            if step >= STEPS || pass.rows != self.worlds {
                return Err("invalid actor step".into());
            }
            launch(
                driver,
                self.record_action,
                CUstream::null(),
                self.worlds,
                32,
                &[
                    head,
                    std,
                    &self.noise,
                    &self.means,
                    &self.deviations,
                    &self.actions,
                    &self.old_log,
                ],
                &[index],
            )
        } else {
            if step > STEPS || pass.rows != self.worlds {
                return Err("invalid critic step".into());
            }
            if self.worlds > 32 {
                return launch(
                    driver,
                    self.record_value,
                    CUstream::null(),
                    self.worlds.div_ceil(256),
                    256,
                    &[head, &self.values],
                    &[index, self.worlds],
                );
            }
            launch(
                driver,
                self.record_value,
                CUstream::null(),
                1,
                self.worlds,
                &[head, &self.values],
                &[index],
            )
        }
    }

    pub(super) fn estimate(&self) -> Result<()> {
        let driver = self.returns.driver;
        launch(
            driver,
            self.estimate,
            CUstream::null(),
            self.worlds.div_ceil(32),
            32,
            &[
                &self.rewards,
                &self.dones,
                &self.values,
                &self.returns,
                &self.raw,
            ],
            &[self.worlds],
        )?;
        self.standardize.apply(&self.raw, &self.advantages)
    }

    pub(super) fn prepare(&self, dir: &Path) -> Result<()> {
        self.estimate()?;
        self.returns.driver.synchronize()?;
        self.verify(dir)?;
        println!(
            "Rollout: {} transitions, sampled actions, log probabilities, returns and normalized advantages exact",
            self.returns.count
        );
        Ok(())
    }

    pub(super) fn verify(&self, dir: &Path) -> Result<()> {
        self.rewards.verify(dir, "rewards")?;
        self.dones.verify(dir, "dones")?;
        self.verify_learning_inputs(dir)
    }

    pub(super) fn verify_learning_inputs(&self, dir: &Path) -> Result<()> {
        self.actions.verify(dir, "actions")?;
        self.old_log.verify(dir, "old_log_prob")?;
        self.returns.verify(dir, "returns")?;
        self.advantages.verify(dir, "advantages")
    }

    /// Use the same time-major layout as the sampling witness.
    pub(super) fn record_live(&self, root: &Path, update: &Path) -> Result<()> {
        for (name, buffer) in [
            ("rewards", &self.rewards),
            ("dones", &self.dones),
            ("noise", &self.noise),
            ("permutation", &self.permutation),
        ] {
            buffer.record(root, name, true)?;
        }
        for (name, buffer) in [
            ("observations", &self.observations),
            ("actions", &self.actions),
            ("old_log_prob", &self.old_log),
            ("returns", &self.returns),
            ("advantages", &self.advantages),
        ] {
            buffer.record(update, name, false)?;
        }
        Ok(())
    }

    pub(super) fn audit_permutation(&self) -> Result<()> {
        let mut data = vec![0; self.permutation.count * 4];
        self.permutation
            .driver
            .copy_bytes_d2h(&mut data, self.permutation.data)?;
        check_permutation(&data, self.permutation.count)
    }

    pub(super) fn audit_finite(&self, resets: bool) -> Result<()> {
        for (name, tensor) in [
            ("observations", &self.observations),
            ("values", &self.values),
            ("noise", &self.noise),
            ("means", &self.means),
            ("deviations", &self.deviations),
            ("dones", &self.dones),
            ("rewards", &self.rewards),
            ("actions", &self.actions),
            ("old_log", &self.old_log),
            ("returns", &self.returns),
            ("advantages", &self.advantages),
        ] {
            let mut data = vec![0.0f32; tensor.count];
            tensor.driver.copy_d2h(&mut data, tensor.data)?;
            check_rollout_tensor(name, &data, resets)?;
        }
        Ok(())
    }

    pub(super) fn update_statistics(&self, actor: &Pass<'_>, critic: &Pass<'_>) -> Result<()> {
        if self.layout.per_step() {
            return Ok(());
        }
        let count = self.worlds * STEPS as u32;
        let input = self.stats.collect(&self.observations, count)?;
        for pass in [actor, critic] {
            pass.normalizer.update(&self.stats, input, count)?;
        }
        Ok(())
    }

    pub(super) fn finish(&self, dir: &Path, actor: &Pass<'_>, critic: &Pass<'_>) -> Result<()> {
        let count = self.worlds * STEPS as u32;
        self.update_statistics(actor, critic)?;
        self.observations.driver.synchronize()?;
        actor.normalizer.verify(dir, "actor", count)?;
        critic.normalizer.verify(dir, "critic", count)?;
        println!("Actor and critic observation statistics exact over {count} rows");
        Ok(())
    }

    pub(super) fn source(&self) -> Gather<'_, 'a> {
        Gather {
            kernel: self.gather,
            rows: self.rows,
            layout: self.layout,
            privileged: self.privileged.as_ref(),
            inputs: [
                &self.permutation,
                &self.observations,
                &self.actions,
                &self.means,
                &self.deviations,
                &self.old_log,
                &self.values,
                &self.advantages,
                &self.returns,
            ],
        }
    }
}

/// Both captured trajectories and the live external optimizer use exactly
/// this time-major input ordering and permutation, repeated for every epoch.
pub(super) struct Gather<'s, 'a> {
    pub(super) kernel: CUfunction,
    pub(super) rows: u32,
    pub(super) layout: Layout,
    pub(super) privileged: Option<&'s Buffer<'a>>,
    pub(super) inputs: [&'s Buffer<'a>; 9],
}

impl Gather<'_, '_> {
    pub(super) fn gather(
        &self,
        stream: CUstream,
        steps: &Buffer<'_>,
        destinations: [&Buffer<'_>; 9],
    ) -> Result<()> {
        let mut args = vec![self.inputs[0], steps];
        args.extend_from_slice(&self.inputs[1..]);
        args.extend(destinations);
        let sizes = [self.layout.actor, self.layout.critic, MINIBATCHES as u32];
        let sizes = if let Some(features) = self.privileged {
            args.push(features);
            &sizes[..]
        } else {
            &sizes[2..]
        };
        launch(
            self.inputs[0].driver,
            self.kernel,
            stream,
            self.rows,
            32,
            &args,
            sizes,
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn shuffle_must_cover_each_transition_once() {
        let bytes = [2u32, 0, 1].map(u32::to_le_bytes).concat();
        assert!(check_permutation(&bytes, 3).is_ok());
        assert!(check_permutation(&bytes[..8], 3).is_err());
        assert!(check_permutation(&bytes[..8], 2).is_err());
        assert!(check_permutation(&[0; 12], 3).is_err());
        let outside = [0u32, 1, 3].map(u32::to_le_bytes).concat();
        assert!(check_permutation(&outside, 3).is_err());
    }

    #[test]
    fn live_audit_catches_inactive_lanes_and_invalid_values() {
        let mut noise = [0f32; 2 * ACTIONS as usize];
        noise[0] = 1.0;
        assert!(check_rollout_tensor("noise", &noise, true).is_err());
        *noise.last_mut().unwrap() = 0.2;
        assert!(check_rollout_tensor("noise", &noise, true).is_ok());
        assert!(check_rollout_tensor("returns", &[1.0, f32::NAN], true).is_err());
        assert!(check_rollout_tensor("deviations", &[0.0], true).is_err());
        assert!(check_rollout_tensor("dones", &[1.0], false).is_err());
        assert!(check_rollout_tensor("dones", &[1.0], true).is_ok());
        assert!(check_rollout_tensor("dones", &[0.5], true).is_err());
    }
}
