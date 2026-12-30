// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Direct, activation-specific prices from four matched Nsight traces.
//! The uninstrumented control supplies the whole-update time and storage.

mod reader;
mod record;
#[cfg(test)]
mod tests;
mod trace;

use super::graph::{Layer, Table};
use super::network::{Network, Ports, Shape};
use crate::{
    Result,
    training_cost::{Measurement, read_recompute},
};
use reader::{Observation, plus};
use record::Record;
use std::{
    collections::BTreeMap,
    io::Write,
    path::{Path, PathBuf},
};
use trace::Trace;

type Series = BTreeMap<u64, Observation>;

#[derive(clap::Parser)]
#[command(
    name = "activation-costs",
    about = "Price actor replay from matched Nsight traces"
)]
pub(crate) struct Capture {
    #[arg(long)]
    control: PathBuf,
    #[arg(long)]
    traces: PathBuf,
    #[arg(long, default_value = "sqlite3")]
    sqlite: PathBuf,
    #[arg(long)]
    output: PathBuf,
}

impl Capture {
    pub(crate) fn run(&self) -> Result<()> {
        let text = extract(&self.control, &self.traces, &self.sqlite)?;
        std::fs::File::create_new(&self.output)?.write_all(text.as_bytes())?;
        Ok(())
    }
}

/// Measure local prices and reserve the largest absolute error in resident
/// memory, relative to the uninstrumented full-retention control.
fn extract(control: &Path, traces: &Path, sqlite: &Path) -> Result<String> {
    let baseline = Record::read(control, 0)?;
    let ports = baseline.actor.ports;
    let network = Network::new(
        ports,
        &baseline.actor.actor_hidden,
        baseline.sample.worlds,
        baseline.sample.horizon,
    )?;
    let mut series = Series::new();
    let mut device = String::new();
    let mut control_log = None;
    for &mask in &network.masks {
        let run = Record::read(&traces.join(format!("r{mask}")), mask)?;
        run.check(&baseline)?;
        let samples = trace::read(sqlite, &traces.join(format!("m{mask}.sqlite")))?;
        let trace = Trace::parse(&samples, &run, mask)?;
        if mask == 0 {
            device = trace.device.into();
            control_log = Some((run.outcomes, trace.forward_calls));
        } else if trace.device != device
            || control_log
                .as_ref()
                .is_none_or(|(log, steps)| log != &run.outcomes || *steps != trace.forward_calls)
        {
            return Err(
                "device, collector count or training results changed between traces".into(),
            );
        }
        let obs = reader::observe(
            &trace,
            &network,
            ports,
            mask,
            run.sample.worlds,
            run.sample.resident_bytes,
        )?;
        series.insert(mask, obs);
    }
    let table = price(network, series, device, baseline.sample)?;
    Network::validate(&baseline.actor, &table)?;
    Ok(toml::to_string(&table)?)
}

fn average(samples: impl Iterator<Item = u64>) -> Result<u64> {
    let (total, n) = samples.fold((0_u128, 0_u128), |(sum, n), t| (sum + u128::from(t), n + 1));
    if n == 0 {
        return Err("missing cost sample".into());
    }
    Ok(((total + n / 2) / n).try_into()?)
}

fn costs(net: &Network, series: &Series) -> Result<Vec<Layer>> {
    let mut layers = Vec::new();
    for (i, &hidden) in net.hidden.iter().enumerate() {
        let keep = average(
            series
                .iter()
                .filter(|(m, _)| *m & hidden.bit() == 0)
                .map(|(_, v)| v.layers[i].forward),
        )?;
        let runs = series
            .iter()
            .filter(|(m, _)| *m & hidden.bit() != 0)
            .map(|(_, v)| plus(v.layers[i].forward, v.layers[i].replay))
            .collect::<Result<Vec<_>>>()?;
        let replay = average(runs.into_iter())?;
        let restore = if net.successor(i).is_some() {
            average(series.values().filter_map(|v| v.layers[i].restore))?
        } else {
            0
        };
        layers.push(hidden.price(keep, replay, restore));
    }
    Ok(layers)
}

fn allowance(layers: &[Layer], series: &Series, control: u64) -> Result<u64> {
    let mut margin = 0;
    for (&mask, obs) in series {
        let mut estimate = control;
        for layer in layers.iter().filter(|layer| mask & (1 << layer.index) != 0) {
            estimate = estimate
                .checked_sub(layer.persistent_bytes)
                .ok_or("impossible activation footprint")?;
        }
        margin = margin.max(obs.bytes.abs_diff(estimate));
    }
    Ok(margin)
}

fn price(net: Network, series: Series, device: String, s: Measurement) -> Result<Table<Shape>> {
    let mean = |active| {
        average(
            series
                .iter()
                .filter(|(m, _)| (*m & net.starts != 0) == active)
                .map(|(_, x)| x.source),
        )
    };
    let source_ns = mean(true)?
        .checked_sub(mean(false)?)
        .ok_or("noisy negative source timing")?;
    let layers = costs(&net, &series)?;
    let allowance_bytes = allowance(&layers, &series, s.resident_bytes)?;
    let table = Table {
        version: 1,
        device,
        campaign: s.deployment,
        worlds: s.worlds,
        horizon: s.horizon,
        source_ns,
        allowance_bytes,
        schedule: s.schedule,
        layers,
        shape: Some(net.shape),
    };
    let layout = table.layout()?;
    if layout.baseline_bytes >= s.resident_bytes || layout.baseline_ns >= s.elapsed_ns {
        return Err("actor profile exceeds its full-update control".into());
    }
    Ok(table)
}
