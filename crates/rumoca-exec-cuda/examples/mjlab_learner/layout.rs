// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the captured observation and action shapes to the generated operators.

use super::{INPUTS, Operators, Result, rollout::ACTIONS};
use rumoca_exec_cuda::{CUmodule, CudaDriver};
use std::{fs, path::Path};

const PER_STEP: u32 = 50001;
const AFTER_UPDATE: u32 = 50502;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct Layout {
    pub(super) actor: u32,
    pub(super) critic: u32,
    pub(super) actions: u32,
    version: u32,
}

impl Layout {
    pub(super) const SHARED: Self = Self {
        actor: INPUTS[0],
        critic: INPUTS[0],
        actions: ACTIONS,
        version: AFTER_UPDATE,
    };

    pub(super) fn capture(root: &Path) -> Result<Self> {
        let marker = root.join("rsl_5_0_1.txt");
        if !marker.try_exists()? {
            return Ok(Self::SHARED);
        }
        if root.join("pollen_3750.txt").try_exists()? {
            return Err("conflicting policy capture formats".into());
        }
        Self::split(&fs::read_to_string(marker)?)
    }

    pub(super) fn split(text: &str) -> Result<Self> {
        let dimensions = text
            .split_whitespace()
            .map(str::parse)
            .collect::<std::result::Result<Vec<u32>, _>>()?;
        let [actor, critic, actions] = dimensions[..] else {
            return Err("expected actor inputs, critic inputs and action count".into());
        };
        Self::new(actor, critic, actions)
    }

    pub(super) fn new(actor: u32, critic: u32, actions: u32) -> Result<Self> {
        if !(2..128).contains(&actor) || !(2..128).contains(&critic) || !(3..32).contains(&actions)
        {
            return Err("unsupported per-step observation or action reduction shape".into());
        }
        Ok(Self {
            actor,
            critic,
            actions,
            version: PER_STEP,
        })
    }

    pub(super) fn per_step(self) -> bool {
        self.version == PER_STEP
    }

    pub(super) fn modules(self, driver: &CudaDriver, build: &Path) -> Result<[CUmodule; 3]> {
        let modules = [
            driver.load_cubin(&build.join("gradient/mlp_gradient.cubin"))?,
            driver.load_cubin(&build.join("schedule/mlp_schedule.cubin"))?,
            driver.load_cubin(&build.join("returns/mlp_returns.cubin"))?,
        ];
        self.check(driver, modules)?;
        Ok(modules)
    }

    pub(super) fn check(
        self,
        driver: &CudaDriver,
        [gradient, _, returns]: [CUmodule; 3],
    ) -> Result<()> {
        // Original 5.5.2 modules predate explicit version and channel counts.
        let revision = driver
            .optional_global_u32(gradient, "MlpUpdateVersionV1")?
            .unwrap_or(AFTER_UPDATE);
        let gae = driver
            .optional_global_u32(returns, "MlpReturnsVersionV1")?
            .unwrap_or(AFTER_UPDATE);
        let actions = driver
            .optional_global_u32(gradient, "MlpActionsV1")?
            .unwrap_or(ACTIONS);
        if revision != self.version || gae != revision || actions != self.actions {
            return Err(
                "capture and generated PPO modules disagree on RSL-RL revision or action count"
                    .into(),
            );
        }
        Ok(())
    }

    pub(super) fn operators<'a>(
        self,
        driver: &'a CudaDriver,
        build: &Path,
    ) -> Result<(Operators<'a>, Option<Operators<'a>>)> {
        let load = |module: &str, features| {
            let mut widths = INPUTS;
            widths[0] = features;
            Operators::new(driver, driver.load_cubin(&build.join(module))?, widths)
        };
        if self.per_step() {
            Ok((
                load("actor/mlp.cubin", self.actor)?,
                Some(load("critic/mlp.cubin", self.critic)?),
            ))
        } else {
            Ok((load("mlp.cubin", self.actor)?, None))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn shape_does_not_silently_select_a_different_learner() -> Result<()> {
        assert!(Layout::split("32 32 29")?.per_step());
        assert!(!Layout::SHARED.per_step());
        assert_eq!(Layout::split("65 80 15\n")?.actions, 15);
        for invalid in [
            "65",
            "65 80 32",
            "128 80 15",
            "65 80 15 5",
            "65 0 15",
            "65 80 33",
        ] {
            assert!(Layout::split(invalid).is_err());
        }
        assert_eq!(Layout::split("61 76 14")?.actions, 14);
        Ok(())
    }
}
