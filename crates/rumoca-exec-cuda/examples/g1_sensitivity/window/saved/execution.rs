// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Translate the selected logical prefixes into exact byte counts using
//! the current module's layouts. The cost fit cannot supply buffer sizes.

use super::{Layout, Request, Result, ReverseLaunch, Window};
use crate::training_cost::MemoryBasis;
use serde::Deserialize;
use std::{fs, path::Path};

#[derive(Deserialize)]
pub(super) struct Plan {
    deployment: String,
    horizon: usize,
    pub(super) budget_bytes: usize,
    #[serde(default)]
    pub(super) memory_basis: MemoryBasis,
    selected: Selection,
}

#[derive(Deserialize)]
struct Selection {
    worlds: usize,
    schedule: Schedule,
    cost: Cost,
}

#[derive(Deserialize)]
struct Cost {
    elapsed_ns: u64,
    resident_bytes: usize,
    allowance_bytes: usize,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Schedule {
    rebuild: u8,
    retained: usize,
    slopes: usize,
    span: Option<usize>,
    max_blocks_per_sm: u32,
}

impl Plan {
    pub(super) fn read(path: &Path, id: &str) -> Result<Self> {
        let plan: Self = toml::from_str(&fs::read_to_string(path)?)?;
        if plan.deployment != id {
            return Err("execution plan deployment mismatch".into());
        }
        Ok(plan)
    }

    pub(super) fn required_bytes(&self) -> Result<usize> {
        let cost = &self.selected.cost;
        cost.resident_bytes
            .checked_add(cost.allowance_bytes)
            .ok_or_else(|| "execution plan memory overflow".into())
    }

    pub(super) fn forecast(&self) -> (u64, usize) {
        (
            self.selected.cost.elapsed_ns,
            self.selected.cost.resident_bytes,
        )
    }

    pub(super) fn launch(&self) -> Result<ReverseLaunch> {
        let key = &self.selected.schedule;
        ReverseLaunch::new(key.span, key.max_blocks_per_sm)
    }

    fn validate(&self, worlds: usize, horizon: usize, rebuild: bool) -> Result<()> {
        let key = &self.selected.schedule;
        if self.horizon != horizon
            || self.selected.worlds != worlds
            || key.rebuild != u8::from(rebuild)
        {
            return Err("execution plan requires the same worlds, horizon and precision".into());
        }
        let cost = &self.selected.cost;
        if cost.elapsed_ns == 0
            || cost.resident_bytes == 0
            || self.required_bytes()? > self.budget_bytes
        {
            return Err("invalid execution plan cost or device budget".into());
        }
        if key.retained > horizon
            || key.slopes >= horizon
            || (key.retained == 0 && key.span.is_some())
            || (rebuild && (key.retained > 1 || key.slopes != 0))
        {
            return Err("incompatible execution plan prefixes".into());
        }
        self.launch()?;
        Ok(())
    }

    fn storage(&self, slot: usize, slope: usize) -> Result<(usize, usize)> {
        let key = &self.selected.schedule;
        if key.slopes > 0 && slope == 0 {
            return Err("execution plan requires reusable derivatives".into());
        }
        let slopes = key
            .slopes
            .checked_mul(slope)
            .ok_or("slope storage overflow")?;
        let budget = key
            .retained
            .checked_mul(slot)
            .and_then(|b| b.checked_add(slopes))
            .ok_or("checkpoint storage overflow")?;
        if budget > self.budget_bytes {
            return Err("execution plan tapes exceed device budget".into());
        }
        Ok((budget, slopes))
    }

    pub(super) fn bind(&self, req: &mut Request, w: &Window<'_>) -> Result<()> {
        self.validate(w.pool.worlds(), w.stages.len(), w.rebuild_actions())?;
        let layout = Layout::new(w.pool.worlds(), w.interval.frames.len())?;
        let (_, slot) = layout.capacity(1, usize::MAX)?;
        let actor = &w.policy.as_ref().ok_or("missing training policy")?.actor;
        (req.budget, req.slopes) = self.storage(slot, actor.slope_record_bytes()?)?;
        req.launch = self.launch()?;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const INPUT: &str = r#"
deployment = "device"
horizon = 64
budget_bytes = 5000
[selected]
worlds = 128
[selected.cost]
elapsed_ns = 84
resident_bytes = 4700
allowance_bytes = 150
[selected.schedule]
span = 4
max_blocks_per_sm = 7
retained = 3
slopes = 2
rebuild = 0
"#;

    #[test]
    fn layout_controls_storage_and_execution_is_shape_bound() -> Result<()> {
        let p: Plan = toml::from_str(INPUT)?;
        p.validate(128, 64, false)?;
        assert_eq!(p.storage(53, 11)?, (181, 22));
        assert!(p.validate(256, 64, false).is_err());
        assert!(p.validate(128, 32, false).is_err());
        assert!(p.validate(128, 64, true).is_err());
        assert!(p.storage(2000, 1).is_err());
        assert!(p.storage(usize::MAX, 1).is_err());
        assert!(p.storage(1, 0).is_err());
        Ok(())
    }

    #[test]
    fn edited_plans_cannot_enable_unsupported_choices() -> Result<()> {
        let mut p: Plan = toml::from_str(INPUT)?;
        p.selected.schedule.slopes = 64;
        assert!(p.validate(128, 64, false).is_err());
        p.selected.schedule.slopes = 0;
        p.selected.schedule.span = None;
        assert!(p.validate(128, 64, false).is_err());
        p.selected.schedule.max_blocks_per_sm = 0;
        p.selected.cost.resident_bytes = 5001;
        assert!(p.validate(128, 64, false).is_err());
        assert!(toml::from_str::<Plan>(&format!("{INPUT}\nother=1")).is_err());
        Ok(())
    }
}
