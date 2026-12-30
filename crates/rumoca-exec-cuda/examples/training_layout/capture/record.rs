// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Validate whole-update timings and compare all nontiming columns.
use super::super::network::read_actor;
use super::{Measurement, Result, read_recompute};
use crate::training_cost::{SAMPLE, actor::Actor};
use std::{fs, path::Path, time::Duration};

pub(super) struct Record {
    pub sample: Measurement,
    pub actor: Actor,
    pub outcomes: Vec<String>,
}

pub(super) fn log(s: &Measurement, text: &str) -> Result<Vec<String>> {
    let mut lines = text.lines();
    if lines.next()
        != Some(
            "update\tseconds\tsteps_per_s\treward\tterminations\tactive\tpolicy_loss\tcritic_loss",
        )
    {
        return Err("unexpected training log columns".into());
    }
    let mut outcomes = Vec::new();
    let mut warm = Duration::ZERO;
    let count = u64::from(s.worlds) * u64::from(s.horizon);
    for (i, line) in lines.enumerate() {
        let cells: Vec<_> = line.split('\t').collect();
        if cells.len() != 8 || cells[0].parse::<usize>()? != i + 1 {
            return Err("incomplete update log".into());
        }
        let seconds = cells[1].parse::<f64>()?;
        let rate = cells[2].parse::<f64>()?;
        if !seconds.is_finite()
            || seconds <= 0.
            || !rate.is_finite()
            || (seconds * rate - count as f64).abs() > count as f64 * 1e-10
        {
            return Err("step rate does not match dimensions".into());
        }
        if i > 0 {
            warm = warm
                .checked_add(Duration::try_from_secs_f64(seconds)?)
                .ok_or("timing overflow")?;
        }
        if ![cells[3], cells[6], cells[7]]
            .iter()
            .all(|s| s.parse::<f64>().is_ok_and(f64::is_finite))
            || cells[4].parse::<u64>()? > count
            || cells[5].parse::<u64>()? > count
        {
            return Err("invalid training outcome".into());
        }
        outcomes.push(cells[3..].join("\t"));
    }
    if outcomes.len() < 3
        || outcomes.len() % 2 == 0
        || warm.as_nanos() / (outcomes.len() - 1) as u128 != u128::from(s.elapsed_ns)
    {
        return Err("warm timing does not match execution.toml".into());
    }
    Ok(outcomes)
}

impl Record {
    pub(super) fn read(path: &Path, mask: u64) -> Result<Self> {
        let mut sample: Measurement = toml::from_str(&fs::read_to_string(path.join(SAMPLE))?)?;
        let actor = read_actor(path)?;
        if sample.schedule.get("cache_products") != Some(&1)
            || read_recompute(&mut sample.schedule, true)? != mask
            || sample.worlds == 0
            || sample.horizon == 0
            || sample.elapsed_ns == 0
            || sample.resident_bytes == 0
            || sample.deployment.is_empty()
        {
            return Err(format!("unexpected profile or mask at {}", path.display()).into());
        }
        let outcomes = log(&sample, &fs::read_to_string(path.join("updates.tsv"))?)?;
        Ok(Self {
            sample,
            actor,
            outcomes,
        })
    }

    pub(super) fn check(&self, control: &Self) -> Result<()> {
        let a = &self.sample;
        let b = &control.sample;
        if a.deployment != b.deployment
            || a.worlds != b.worlds
            || a.horizon != b.horizon
            || a.schedule != b.schedule
            || a.memory_basis != b.memory_basis
            || self.actor != control.actor
        {
            return Err(
                "control and traced workloads must use the same deployment and schedule".into(),
            );
        }
        if !self.outcomes.starts_with(&control.outcomes)
            && !control.outcomes.starts_with(&self.outcomes)
        {
            return Err("activation policy changed a training outcome".into());
        }
        Ok(())
    }
}
