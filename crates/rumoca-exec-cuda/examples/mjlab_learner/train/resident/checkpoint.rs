// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! At a rollout boundary neither gradients nor replay scratch are live. The
//! plant is responsible for providing matching state and observations on load.

use super::{BATCHES, Learner, Phase, Result, STEPS};
use std::{fs, path::Path};

#[derive(serde::Serialize, serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct State {
    rsl_version: u32,
    shape: [u32; 4],
    update: u32,
    seed: u32,
    offset: u32,
}

impl Learner<'_> {
    fn state(&self) -> State {
        let r = &self.rollout;
        State {
            rsl_version: 50001,
            shape: [r.worlds, r.layout.actor, r.layout.critic, r.layout.actions],
            update: self.updates,
            seed: self.seed,
            offset: self.offset,
        }
    }

    pub(super) fn initialize(&mut self, dir: &Path) -> Result<()> {
        let metadata = dir.join("learner.json");
        if !metadata.try_exists()? {
            self.actor.training.reset(&dir.join("actor/000"))?;
            return self.critic.training.reset(&dir.join("critic/000"));
        }
        let state: State = serde_json::from_slice(&fs::read(metadata)?)?;
        let expected = self.state();
        if state.rsl_version != expected.rsl_version
            || state.shape != expected.shape
            || state.seed != expected.seed
            || !state.offset.is_multiple_of(4)
        {
            return Err("incompatible PPO checkpoint shape, version or random stream".into());
        }
        let rows = state
            .update
            .checked_mul(STEPS as u32 * self.rollout.worlds)
            .ok_or("PPO checkpoint observation count overflow")?;
        for (name, model) in [("actor", &self.actor), ("critic", &self.critic)] {
            let path = dir.join(name);
            model.training.restore(&path)?;
            model.pass.normalizer.restore(&path, rows)?;
        }
        let rate = fs::read(dir.join("rate.bin"))?;
        if !(1e-5..=1e-2).contains(&f64::from_le_bytes(rate.as_slice().try_into()?)) {
            return Err("invalid PPO checkpoint learning rate".into());
        }
        let steps = state
            .update
            .checked_mul(BATCHES as u32)
            .ok_or("PPO step overflow")?;
        let driver = self.raw.driver;
        driver.copy_bytes_h2d(self.batch.rate.data, &rate)?;
        driver.copy_bytes_h2d(self.batch.steps.data, &steps.to_le_bytes())?;
        self.updates = state.update;
        self.offset = state.offset;
        Ok(())
    }

    /// Save into a fresh directory, with the metadata written last. Supply the
    /// resulting directory as Config.weights to continue with the same seed.
    pub(crate) fn save(&self, dir: &Path) -> Result<()> {
        if self.phase != Phase::Idle {
            return Err("save the PPO learner only at a complete update boundary".into());
        }
        self.raw.driver.synchronize()?;
        fs::create_dir(dir)?;
        for (name, model) in [("actor", &self.actor), ("critic", &self.critic)] {
            let path = dir.join(name);
            fs::create_dir(&path)?;
            model.training.record_live(&path)?;
            model.pass.normalizer.save(&path)?;
        }
        self.batch.rate.record(dir, "rate", false)?;
        fs::write(
            dir.join("learner.json"),
            serde_json::to_vec_pretty(&self.state())?,
        )?;
        Ok(())
    }
}
