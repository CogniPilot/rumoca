// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{
    Result, grid,
    interleaved::{self, Images},
    tiles,
};
use rumoca_phase_schedule::worksharing::{
    LaunchLimits, LaunchShape, launch_bounds_candidates, register_bound_candidates, resident_blocks,
};
use std::{collections::BTreeMap, fs, path::Path};

pub type Plan = [u32; 15];
pub type Entry = [u32; 11];

pub(super) fn decode_plan(line: &str) -> Result<Plan> {
    // Older traces used scalar stores and omitted one or both consumer flags.
    let mut plan = Plan::default();
    plan[14] = 1;
    match line.split_whitespace().count() {
        12 => plan[..12].copy_from_slice(&fields::<12>(line)?),
        13 => plan[..13].copy_from_slice(&fields::<13>(line)?),
        14 => plan[..14].copy_from_slice(&fields::<14>(line)?),
        _ => plan = fields(line)?,
    }
    if !matches!(plan[14], 1 | 2 | 4) {
        return Err("invalid compact store width".into());
    }
    if plan[13] > 1 {
        return Err("unknown fold placement".into());
    }
    if plan[7] > 8 {
        return Err("invalid maximum triangle rows".into());
    }
    if plan[12] > 1 {
        return Err("unknown warp control deployment".into());
    }
    Ok(plan)
}

pub fn columns(plan: Plan, stage: usize) -> Entry {
    let i = stage * 4;
    [
        plan[i],
        plan[i + 1],
        plan[i + 2],
        plan[i + 3],
        plan[8],
        plan[9],
        if stage == 0 {
            plan[10].min(1)
        } else {
            plan[10]
        },
        if stage == 0 { 0 } else { plan[11] },
        if stage == 0 { 0 } else { plan[12] },
        if stage == 0 { 0 } else { plan[13] },
        if stage == 0 { plan[14] } else { 1 },
    ]
}

pub(super) fn fields<const N: usize>(row: &str) -> Result<[u32; N]> {
    Ok(row
        .split_whitespace()
        .map(str::parse)
        .collect::<std::result::Result<Vec<_>, _>>()?
        .try_into()
        .map_err(|_| "unexpected profile field count")?)
}

#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub struct Device {
    pub hw: LaunchLimits,
    pub reserve: u32,
    pub sector_bytes: u32,
    quantum: u32,
    capability: (u32, u32),
}

impl Device {
    fn read(path: &Path) -> Result<Self> {
        let input = fs::read_to_string(path.join("device.tsv"))?;
        let [
            major,
            minor,
            sms,
            warp,
            threads,
            blocks,
            registers,
            shared,
            reserve,
        ] = fields(input.lines().nth(1).ok_or("empty device")?)?;
        let mut profile = grid::DEFAULT_P;
        for row in fs::read_to_string("device-overrides.tsv")?.lines() {
            let (name, value) = row.split_once('\t').ok_or("bad hardware override")?;
            let i =
                grid::p_slot(&format!("grid.gpu.{name}")).ok_or("unknown hardware parameter")?;
            profile[i] = value.parse::<u32>()? as f64;
        }
        let get = |name: &str| -> Result<u32> {
            let value =
                profile[grid::p_slot(&format!("grid.gpu.{name}")).ok_or("missing GPU field")?];
            if value < 1. || value.fract() != 0.0 || value > u32::MAX as f64 {
                return Err("invalid allocation granularity".into());
            }
            Ok(value as u32)
        };
        if sms == 0
            || warp != 32
            || threads < warp
            || blocks == 0
            || registers == 0
            || shared == 0
            || get("registerQuantum")? % warp != 0
            || get("warpSize")? != warp
            || get("registersPerSm")? != registers
            || get("warpsPerSm")? * warp != threads
            || get("blocksPerSm")? != blocks
            || get("sharedBytesPerSm")? != shared
            || get("multiprocessors")? != sms
        {
            return Err(
                "GPU disagrees with the Modelica device. Supply the device allocation profile"
                    .into(),
            );
        }
        Ok(Self {
            hw: LaunchLimits {
                multiprocessors: sms,
                warp_size: warp,
                warps_per_sm: threads / warp,
                blocks_per_sm: blocks,
                registers_per_sm: registers,
                register_partitions: get("schedulersPerSm")?,
                registers_per_thread: get("registersPerThread")?,
                register_granularity: get("registerQuantum")? / warp,
                shared_bytes_per_sm: shared,
            },
            reserve,
            sector_bytes: get("sectorBytes")?,
            quantum: get("sharedQuantum")?,
            capability: (major, minor),
        })
    }

    fn shape(self, worlds: u32, registers: u32, shared: u32) -> LaunchShape {
        let bytes = shared
            .saturating_add(self.reserve)
            .div_ceil(self.quantum)
            .saturating_mul(self.quantum);
        LaunchShape {
            blocks: worlds,
            threads: self.hw.warp_size,
            shared_bytes: bytes,
            default_registers: registers,
        }
    }

    pub fn resident(self, worlds: u32, registers: u32, shared: u32) -> u32 {
        resident_blocks(self.hw, self.shape(worlds, registers, shared))
    }

    pub fn bounds(self, worlds: u32, shared: u32, baseline: u32) -> Vec<u32> {
        let mut choices = vec![0, baseline];
        choices.extend(
            launch_bounds_candidates(self.hw, self.shape(worlds, 0, shared))
                .into_iter()
                .flatten(),
        );
        choices.extend(register_bound_candidates(self.hw, self.hw.warp_size));
        choices.sort_unstable();
        choices.dedup();
        choices
    }
}

#[derive(Clone, Copy, Debug)]
pub struct Case {
    pub worlds: u32,
    ticks: usize,
    pub graph: f64,
    paired: Option<f64>,
    pub stages: [f64; 2],
}

#[derive(Debug)]
pub struct Trial {
    pub device: Device,
    images: Option<Images>,
    pub side: Option<u32>,
    pub plan: Plan,
    pub used: [[u32; 4]; 2],
    pub cases: BTreeMap<String, Case>,
}

pub(super) fn median(mut values: Vec<u64>) -> Result<f64> {
    if values.len() < 3 || values.contains(&0) {
        return Err("expected positive repeated measurements".into());
    }
    values.sort_unstable();
    Ok(0.5 * (values[(values.len() - 1) / 2] as f64 + values[values.len() / 2] as f64))
}

type StageRows = BTreeMap<(u32, u32), [u32; 2]>;

fn sample(path: &Path, plan: Plan, paired: bool) -> Result<(Case, [[u32; 4]; 2])> {
    let mut events = StageRows::new();
    let mut allocated = [[0; 4]; 2];
    let mut n = 0;
    for row in fs::read_to_string(path.join("stages.tsv"))?.lines().skip(1) {
        let [
            stage,
            worlds,
            threads,
            workers,
            bins,
            bytes,
            regs,
            shared,
            local,
            resident,
            round,
            tick,
            ns,
        ] = fields(row)?;
        if stage > 1
            || worlds == 0
            || (worlds != n && n != 0)
            || threads != 32
            || workers != threads
            || bins != plan[8]
            || bytes == 0
            || resident == 0
            || regs == 0
            || round == 0
            || ns == 0
        {
            return Err("invalid stage capture".into());
        }
        n = worlds;
        let i = stage as usize;
        let used = [regs, shared, local, resident];
        if allocated[i] != [0; 4] && allocated[i] != used {
            return Err("allocation changed between ticks".into());
        }
        allocated[i] = used;
        let slot = &mut events.entry((round, tick)).or_default()[i];
        if *slot != 0 {
            return Err("duplicate stage observation".into());
        }
        *slot = ns;
    }
    let (ticks, stages) = measured_stages(events)?;
    let (graph, paired) = interleaved::measure(path, paired)?;
    Ok((
        Case {
            worlds: n,
            ticks,
            graph,
            paired,
            stages,
        },
        allocated,
    ))
}

// Stage markers and intact replays have independent repetition counts.
// Each round of the stage measurement must cover the same whole trajectory.
fn measured_stages(events: StageRows) -> Result<(usize, [f64; 2])> {
    let ticks = events.keys().take_while(|(round, _)| *round == 1).count();
    if ticks == 0 || !events.len().is_multiple_of(ticks) {
        return Err("incomplete stage round".into());
    }
    let mut sums = vec![[0u64; 2]; events.len() / ticks];
    for (index, ((round, tick), time)) in events.into_iter().enumerate() {
        if time.contains(&0)
            || (round as usize, tick as usize) != (1 + index / ticks, index % ticks)
        {
            return Err("missing stage, round or tick".into());
        }
        for (i, ns) in time.into_iter().enumerate() {
            sums[index / ticks][i] += u64::from(ns);
        }
    }
    let stage = |i: usize| median(sums.iter().map(|x| x[i]).collect());
    Ok((ticks, [stage(0)?, stage(1)?]))
}

impl Trial {
    pub fn read(input: &Path, index: u32) -> Result<Self> {
        Self::load(&input.join(format!("trial-{index:03}")))
    }

    pub fn load(path: &Path) -> Result<Self> {
        let plan = decode_plan(&fs::read_to_string(path.join("knobs.tsv"))?)?;
        let mut machine = None;
        let mut cases = BTreeMap::new();
        for i in 0.. {
            let dir = path.join(format!("capture{i}"));
            if !dir.is_dir() {
                break;
            }
            let images = Images::read(&dir)?;
            let side = tiles::read_side(&dir)?;
            for item in fs::read_dir(dir)? {
                let case = item?.path();
                if !case.is_dir() {
                    continue;
                }
                let (data, used) = sample(&case, plan, images.is_some_and(Images::paired))?;
                let config = (Device::read(&case)?, used, images, side);
                if machine
                    .replace(config)
                    .is_some_and(|previous| previous != config)
                {
                    return Err("distinct devices or binaries in trial".into());
                }
                cases.insert(
                    case.strip_prefix(&path)?.to_string_lossy().into_owned(),
                    data,
                );
            }
        }
        let (device, used, images, side) = machine.ok_or("missing stage profiles")?;
        Ok(Self {
            device,
            images,
            side,
            plan,
            used,
            cases,
        })
    }

    pub fn check(&self, base: &Self) -> Result<()> {
        if let Some(images) = self.images {
            images.check(base.images)?;
        }
        if self.device != base.device
            || self.side != base.side
            || self.cases.len() != base.cases.len()
            || self.cases.iter().any(|(key, c)| {
                base.cases
                    .get(key)
                    .is_none_or(|b| b.worlds != c.worlds || b.ticks != c.ticks)
            })
        {
            return Err("tuning workload changed".into());
        }
        Ok(())
    }

    /// Retain every fixture at this grid size, preserving the case keys
    /// used for same-workload checks and the measured device allocation.
    pub fn at_size(&self, worlds: u32) -> Result<Self> {
        let cases: BTreeMap<_, _> = self
            .cases
            .iter()
            .filter(|(_, case)| case.worlds == worlds)
            .map(|(key, case)| (key.clone(), *case))
            .collect();
        if cases.is_empty() {
            return Err("missing grid size in trial".into());
        }
        Ok(Self { cases, ..*self })
    }

    pub fn worlds(&self) -> u32 {
        self.cases
            .values()
            .map(|c| c.worlds)
            .max()
            .unwrap_or_default()
    }

    pub fn ratio(&self, base: &Self, stage: Option<usize>) -> (f64, f64) {
        let mut logs = 0.;
        let mut worst = 0.0_f64;
        for (k, c) in &self.cases {
            let b = &base.cases[k];
            let ratio = match stage {
                Some(i) => c.stages[i] / b.stages[i],
                None => c.paired.unwrap_or(c.graph / b.graph),
            };
            worst = worst.max(ratio);
            logs += ratio.ln();
        }
        ((logs / self.cases.len() as f64).exp(), worst)
    }
}

#[cfg(test)]
mod measurement_tests {
    use super::*;

    #[test]
    fn grid_subsets_keep_all_matching_fixtures_and_their_identity() {
        let sample = |worlds, graph| Case {
            worlds,
            graph,
            paired: None,
            ticks: 2,
            stages: [graph * 0.25, graph * 0.75],
        };
        let trial = Trial {
            images: None,
            side: Some(16),
            device: Device {
                hw: LaunchLimits {
                    multiprocessors: 2,
                    warp_size: 32,
                    warps_per_sm: 16,
                    blocks_per_sm: 8,
                    registers_per_sm: 32768,
                    register_partitions: 2,
                    registers_per_thread: 255,
                    register_granularity: 8,
                    shared_bytes_per_sm: 49152,
                },
                reserve: 0,
                quantum: 256,
                capability: (8, 6),
                sector_bytes: 32,
            },
            used: [[32, 0, 0, 8]; 2],
            plan: [8, 2, 0, 1, 4, 1, 0, 0, 0, 0, 0, 0, 0, 0, 1],
            cases: BTreeMap::from([
                ("batch/a".into(), sample(128, 20.)),
                ("batch/b".into(), sample(128, 50.)),
                ("single/a".into(), sample(1, 2.)),
            ]),
        };
        let mut batch = trial.at_size(128).unwrap();
        assert_eq!(batch.cases.len(), 2);
        assert_eq!(batch.used, trial.used);
        assert_eq!(batch.side, trial.side);
        let mut other = trial.at_size(128).unwrap();
        other.side = Some(12);
        assert!(other.check(&batch).is_err());
        other.side = None;
        assert!(other.check(&batch).is_err());
        assert_eq!(batch.worlds(), 128);
        assert_eq!(trial.at_size(1).unwrap().worlds(), 1);
        assert!(trial.at_size(2).is_err());
        batch.cases.get_mut("batch/b").unwrap().graph *= 4.;
        let reference = trial.at_size(128).unwrap();
        assert_eq!(batch.ratio(&reference, None), (2., 4.));
        let renamed = batch.cases.remove("batch/b").unwrap();
        batch.cases.insert("batch/c".into(), renamed);
        assert!(batch.check(&reference).is_err());
    }

    #[test]
    fn marker_pairs_cover_each_complete_round_once() {
        let mut rows = StageRows::new();
        for round in 1..=4 {
            for tick in 0..4 {
                rows.insert((round, tick), [round, 2 * round]);
            }
        }
        assert_eq!(measured_stages(rows.clone()).unwrap(), (4, [10., 20.]));
        rows.remove(&(4, 3));
        assert!(measured_stages(rows.clone()).is_err());
        rows.insert((4, 4), [1, 1]);
        assert!(measured_stages(rows.clone()).is_err());
        rows.retain(|(r, _), _| *r != 2);
        assert!(measured_stages(rows).is_err());
    }
}
