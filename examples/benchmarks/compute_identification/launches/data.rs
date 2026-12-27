// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! One deployment, with observations grouped by mode, entry and launch coordinate.

use super::Result;
use rumoca_pass_schedule::worksharing::{cyclic::Cyclic, grid::Domain};
use std::{collections::BTreeMap, fs, path::Path};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Device {
    pub major: u32,
    pub minor: u32,
    pub sms: u32,
    pub warp: u32,
    pub warps: u32,
    pub blocks: u32,
    pub registers: u32,
    pub shared: u32,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Entry {
    pub worlds: u32,
    pub device: Device,
    pub domain: Domain,
    pub cyclic: Option<Cyclic>,
    pub baseline: u32,
    pub registers: u32,
    pub local: u32,
    pub shared: u32,
    pub residency: BTreeMap<u32, u32>,
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Key {
    pub mode: String,
    pub symbol: String,
}

pub struct Series {
    pub entry: Entry,
    pub samples: BTreeMap<u32, Vec<u64>>,
}

pub type Dataset = BTreeMap<Key, Series>;

fn positive(value: &str) -> Result<u32> {
    Ok(value.parse::<std::num::NonZeroU32>()?.get())
}

fn device(row: &[&str]) -> Result<Device> {
    Ok(Device {
        major: positive(row[3])?,
        minor: row[4].parse()?,
        sms: positive(row[5])?,
        warp: positive(row[6])?,
        warps: positive(row[16])?,
        blocks: positive(row[17])?,
        registers: positive(row[18])?,
        shared: positive(row[19])?,
    })
}

fn decode(row: &[&str], device: Device) -> Result<Entry> {
    let worlds = positive(row[2])?;
    let teams = positive(row[7])?;
    let block = row[14].parse::<u32>()?;
    let team = positive(row[15])?;
    let cyclic = if block == 0 {
        if team != 1 {
            return Err("unsupported scalar team".into());
        }
        None
    } else {
        Some(
            Cyclic::new(worlds, teams / worlds, team, device.warp, block)
                .ok_or("invalid cyclic work domain")?,
        )
    };
    let domain = Domain::new(worlds, teams / worlds, team)
        .filter(|d| d.teams() == teams)
        .ok_or("invalid work domain")?;
    let baseline = positive(row[8])?;
    let mut residency = BTreeMap::new();
    for value in row[13].split(',') {
        let (w, b) = value.split_once(':').ok_or("invalid admission record")?;
        let width = positive(w)?;
        let resident = positive(b)?;
        let legal = match cyclic {
            Some(grid) => {
                grid.assign(width).is_some()
                    && residency.values().next().is_none_or(|&r| r == resident)
            }
            None => domain.partition(width).is_some(),
        };
        let threads = cyclic.map_or(width, Cyclic::block);
        if !legal
            || !threads.is_multiple_of(device.warp)
            || resident > device.blocks
            || threads / device.warp > device.warps / resident
            || residency.insert(width, resident).is_some()
        {
            return Err("illegal resident grid".into());
        }
    }
    if !residency.contains_key(&baseline) {
        return Err("reference partition is not admitted".into());
    }
    Ok(Entry {
        worlds,
        device,
        domain,
        cyclic,
        baseline,
        registers: row[10].parse()?,
        local: row[11].parse()?,
        shared: row[12].parse()?,
        residency,
    })
}

fn key(row: &[&str]) -> Result<Key> {
    if !matches!(row[0], "deterministic" | "nondeterministic")
        || row[1].is_empty()
        || !row[1]
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b == b'_')
    {
        return Err("unknown mode or invalid entry name".into());
    }
    Ok(Key {
        mode: row[0].to_owned(),
        symbol: row[1].to_owned(),
    })
}

pub fn load(path: &Path) -> Result<Dataset> {
    let mut entries = Dataset::new();
    let mut platform = None;
    for line in fs::read_to_string(path)?.lines() {
        let row: [&str; 21] = line
            .split('\t')
            .collect::<Vec<_>>()
            .try_into()
            .map_err(|_| "invalid launch observation")?;
        let descriptor = decode(&row, device(&row)?)?;
        let deployment = (descriptor.device, descriptor.worlds);
        if platform
            .replace(deployment)
            .is_some_and(|v| v != deployment)
        {
            return Err("mixed devices or deployment widths".into());
        }
        let width = positive(row[9])?;
        let ns = row[20].parse::<std::num::NonZeroU64>()?.get();
        let series = entries.entry(key(&row)?).or_insert_with(|| Series {
            entry: descriptor.clone(),
            samples: BTreeMap::new(),
        });
        if series.entry != descriptor || !descriptor.residency.contains_key(&width) {
            return Err("incompatible shape, compiled entry or launch".into());
        }
        series.samples.entry(width).or_default().push(ns);
    }
    Ok(entries)
}

pub fn check(base: &Dataset, data: &Dataset) -> Result<()> {
    if base.is_empty() || !base.keys().eq(data.keys()) {
        return Err("missing or extra profiled entries".into());
    }
    for (key, series) in base {
        if series.entry != data[key].entry
            || series.samples.len() != 1
            || !series.samples.contains_key(&series.entry.baseline)
        {
            return Err(format!("inconsistent reference data for {}", key.symbol).into());
        }
    }
    Ok(())
}

impl Series {
    pub fn median(&self, width: u32) -> Result<f64> {
        let mut ns = self.samples.get(&width).ok_or("unobserved launch")?.clone();
        if ns.len() < 3 {
            return Err("need at least three GPU events per partition".into());
        }
        ns.sort_unstable();
        Ok((ns[(ns.len() - 1) / 2] as f64 + ns[ns.len() / 2] as f64) * 0.5)
    }

    pub fn base(&self) -> Result<f64> {
        self.median(self.entry.baseline)
    }
}
