// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Give every priced execution shape a choice of retained or recomputed
//! activations. The general layout search prices a conversion once, even
//! when both stacks demand regenerated inputs. A recorded time always wins.

mod alternatives;
mod capture;
mod graph;
mod network;
#[cfg(test)]
mod tests;

use super::{
    Experiment, Key, Result, Search, Trial, Worlds, measured,
    training_cost::{read_recompute, record_recompute},
};
pub(super) use alternatives::Forecast;
pub(super) use capture::Capture;
use graph::Table;
use rumoca_phase_schedule::layout::{self, LayoutError};
use std::{fs, path::Path};

pub(super) fn offer(
    profile: &mut Experiment,
    search: &Search,
    path: &Path,
    budget: usize,
) -> Result<Option<Forecast>> {
    let table: Table<network::Shape> = toml::from_str(&fs::read_to_string(path)?)?;
    let dirs = profile
        .controls
        .get(&(table.worlds, table.schedule.clone()))
        .ok_or("activation prices require a measured full-retention control")?;
    for dir in dirs {
        network::Network::validate(&network::read_actor(dir)?, &table)?;
    }
    propose(profile, search, table, budget)
}

fn propose<S>(
    profile: &mut Experiment,
    search: &Search,
    table: Table<S>,
    budget: usize,
) -> Result<Option<Forecast>> {
    let priced = table.layout()?;
    let n = Worlds::new(table.worlds).ok_or("empty layout batch")?;
    if table.campaign != profile.deployment || table.horizon != profile.horizon.get() {
        return Err("layout prices are for a different deployment or horizon".into());
    }
    let mut key = table.schedule;
    if key.get("cache_products") != Some(&1) || read_recompute(&mut key, true)? != 0 {
        return Err("expected the all-products schedule for the baseline".into());
    }
    let base = measured(&profile.model, &key, n)
        .ok_or("layout forecast needs a matching measured all-products control")?;
    let fixed = base
        .resident_bytes
        .checked_sub(priced.baseline_bytes)
        .ok_or("activation storage exceeds the measured control")?;
    let common_ns = base
        .elapsed_ns
        .checked_sub(priced.baseline_ns)
        .ok_or("activation time exceeds the measured control")?;
    if !search.sizes.contains(&n) || search.host_cost(n, &key).1.is_some() {
        return Ok(None);
    }
    let Some(capacity) = search
        .budget
        .checked_sub(fixed)
        .and_then(|b| b.checked_sub(table.allowance_bytes))
    else {
        return Ok(None);
    };
    let analysis = match layout::analyze_resident(&priced.regions, &priced.bytes, capacity, budget)
    {
        Ok(p) => p,
        Err(LayoutError::Infeasible { .. }) => return Ok(None),
        Err(e) => return Err(e.into()),
    };
    let choice = &analysis.best.plan.selection;
    let mut forecast = Forecast {
        worlds: n,
        control: key.clone(),
        evaluations: analysis.evaluations,
        allowance_bytes: table.allowance_bytes,
        optimum_ns: common_ns
            .checked_add(choice.duration_ns)
            .ok_or("activation time overflow")?,
        recomputed: alternatives::replay(&table.layers, &choice.choices),
        alternatives: Vec::new(),
    };
    forecast.explain(&analysis, &table.layers, fixed)?;
    let mask = forecast.recomputed.iter().fold(0, |m, i| m | (1u64 << i));
    if mask != 0 {
        record_recompute(&mut key, mask);
        profile.model.project_layout(
            Trial {
                schedule: key,
                worlds: n.get(),
                elapsed_ns: forecast.optimum_ns,
                resident_bytes: fixed + analysis.best.resident_bytes,
            },
            table.allowance_bytes,
            analysis.evaluations,
        )?;
    }
    Ok(Some(forecast))
}
