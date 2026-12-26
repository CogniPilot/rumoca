// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Build rollout storage from the network outputs, the environment stream,
//! standard normal draws and a single permutation shared by all epochs.

use super::{Buffer, INPUTS, MINIBATCHES, Pass, Result, STEPS, launch, verify};
use rumoca_exec_cuda::{CUfunction, CUmodule, CUstream, CudaDriver};
use std::{fs, path::Path};

pub(super) const ACTIONS: u32 = 29;

pub(super) enum Inputs {
    Recorded,
    LiveWithFixedDraws,
    Live,
}

pub(super) struct Rollout<'a> {
    pub(super) worlds: u32,
    pub(super) rows: u32,
    pub(super) permutation: Buffer<'a>,
    pub(super) noise: Buffer<'a>,
    pub(super) observations: Buffer<'a>,
    pub(super) rewards: Buffer<'a>,
    pub(super) dones: Buffer<'a>,
    pub(super) actions: Buffer<'a>,
    means: Buffer<'a>,
    deviations: Buffer<'a>,
    old_log: Buffer<'a>,
    values: Buffer<'a>,
    returns: Buffer<'a>,
    raw: Buffer<'a>,
    advantages: Buffer<'a>,
    feed: CUfunction,
    record_action: CUfunction,
    record_value: CUfunction,
    gather: CUfunction,
    estimate: CUfunction,
    standardize: CUfunction,
    stats: CUfunction,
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

fn observations<'a>(driver: &'a CudaDriver, capture: &Path, worlds: u32) -> Result<Buffer<'a>> {
    // The flat preset shares its policy observations with the critic. The
    // extra row at the end is for bootstrapping only, outside the permutation.
    let rows = (STEPS as u32 + 1) * worlds;
    let history = Buffer::matrix(driver, rows, INPUTS[0])?;
    let mut input = Vec::with_capacity(history.count);
    for step in 0..=STEPS {
        let network = if step == STEPS { "critic" } else { "actor" };
        let dir = capture.join(format!("{network}/{step:03}"));
        input.extend(verify::load(&dir, "input", (worlds * INPUTS[0]) as usize)?);
    }
    driver.copy_h2d(history.data, &input)?;
    Ok(history)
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
        let storage = capture.join("rollout");
        let dir = &storage;
        let count = STEPS as u32 * worlds;
        let tensor = |width| Buffer::matrix(driver, count, width);
        let permutation = tensor(1)?;
        let noise = tensor(ACTIONS)?;
        if !matches!(inputs, Inputs::Live) {
            let bytes = fs::read(dir.join("permutation.bin"))?;
            check_permutation(&bytes, permutation.count)?;
            driver.copy_bytes_h2d(permutation.data, &bytes)?;
            noise.load(dir, "noise")?;
        }
        let rewards = tensor(1)?;
        let dones = tensor(1)?;
        let flags = verify::load(dir, "dones", dones.count)?;
        if !flags.iter().all(|&v| v == 0.0 || v == 1.0) {
            return Err("expected binary termination flags".into());
        }
        let observations = if !matches!(inputs, Inputs::Recorded) {
            if flags.iter().any(|&v| v != 0.0) {
                return Err("live PPO check requires an uninterrupted rollout".into());
            }
            Buffer::matrix(driver, count + worlds, INPUTS[0])?
        } else {
            rewards.load(dir, "rewards")?;
            driver.copy_h2d(dones.data, &flags)?;
            observations(driver, capture, worlds)?
        };
        Ok(Self {
            worlds,
            rows: count / MINIBATCHES as u32,
            permutation,
            noise,
            rewards,
            dones,
            observations,
            actions: tensor(ACTIONS)?,
            means: tensor(ACTIONS)?,
            deviations: tensor(ACTIONS)?,
            old_log: tensor(1)?,
            values: Buffer::matrix(driver, count + worlds, 1)?,
            returns: tensor(1)?,
            raw: tensor(1)?,
            advantages: tensor(1)?,
            feed: driver.get_function(grad, "mlp_read_observation")?,
            record_action: driver.get_function(grad, "mlp_record_action")?,
            record_value: driver.get_function(grad, "mlp_record_value")?,
            gather: driver.get_function(grad, "mlp_gather")?,
            estimate: driver.get_function(gae, "mlp_returns")?,
            standardize: driver.get_function(gae, "mlp_standardize")?,
            stats: driver.get_function(gae, "mlp_update_statistics")?,
        })
    }

    pub(super) fn feed(&self, pass: &Pass<'_>, step: usize) -> Result<()> {
        if step > STEPS || pass.rows != self.worlds {
            return Err("invalid observation step".into());
        }
        launch(
            self.observations.driver,
            self.feed,
            CUstream::null(),
            self.worlds,
            INPUTS[0],
            &[&self.observations, &pass.observations],
            &[step.try_into()?],
        )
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
            1,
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
        launch(
            driver,
            self.standardize,
            CUstream::null(),
            1,
            512,
            &[&self.raw, &self.advantages],
            &[self.returns.count.try_into()?],
        )?;
        Ok(())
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

    pub(super) fn audit_finite(&self, resets: bool) -> Result<()> {
        for tensor in [
            &self.dones,
            &self.rewards,
            &self.actions,
            &self.old_log,
            &self.returns,
            &self.advantages,
        ] {
            let mut data = vec![0.0f32; tensor.count];
            tensor.driver.copy_d2h(&mut data, tensor.data)?;
            if data.iter().any(|v| !v.is_finite()) {
                return Err("nonfinite PPO rollout".into());
            }
            if tensor.data == self.dones.data
                && data.iter().any(|&v| v != 0.0 && (!resets || v != 1.0))
            {
                return Err("unexpected termination in PPO rollout".into());
            }
        }
        Ok(())
    }

    pub(super) fn update_statistics(&self, actor: &Pass<'_>, critic: &Pass<'_>) -> Result<()> {
        let count = self.worlds * STEPS as u32;
        for pass in [actor, critic] {
            pass.normalizer
                .update(self.stats, &self.observations, count)?;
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

    pub(super) fn gather(
        &self,
        stream: CUstream,
        steps: &Buffer<'_>,
        destinations: [&Buffer<'_>; 9],
    ) -> Result<()> {
        let mut args = vec![&self.permutation, steps];
        args.extend([
            &self.observations,
            &self.actions,
            &self.means,
            &self.deviations,
            &self.old_log,
            &self.values,
            &self.advantages,
            &self.returns,
        ]);
        args.extend(destinations);
        launch(
            self.returns.driver,
            self.gather,
            stream,
            self.rows,
            32,
            &args,
            &[MINIBATCHES as u32],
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
}
