// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{Result, grid};
use rumoca_pass_schedule::worksharing::{
    LaunchLimits, LaunchShape, launch_bounds_candidates, resident_blocks,
};
use std::{collections::BTreeMap, fs, path::Path};

pub type Plan = [u32; 13];
pub type Entry = [u32; 9];

pub(super) fn decode_plan(line: &str) -> Result<Plan> {
    // Legacy measurements predate the alternative consumer control.
    let plan = if line.split_whitespace().count() == 12 {
        let mut plan = [0; 13];
        plan[..12].copy_from_slice(&fields::<12>(line)?);
        plan
    } else {
        fields(line)?
    };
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
        choices.sort_unstable();
        choices.dedup();
        choices
    }
}

#[derive(Debug)]
pub struct Case {
    pub worlds: u32,
    pub graph: f64,
    pub stages: [f64; 2],
}

#[derive(Debug)]
pub struct Trial {
    pub device: Device,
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

fn sample(path: &Path, plan: Plan) -> Result<(Case, [[u32; 4]; 2])> {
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
    let mut sums = BTreeMap::<u32, [u64; 2]>::new();
    let mut last = None;
    for ((round, tick), time) in events {
        if time.contains(&0) || (tick > 0 && last != Some((round, tick - 1))) {
            return Err("missing stage or tick".into());
        }
        last = Some((round, tick));
        for (i, ns) in time.into_iter().enumerate() {
            sums.entry(round).or_default()[i] += u64::from(ns);
        }
    }
    let intact = fs::read_to_string(path.join("graph.tsv"))?
        .lines()
        .skip(1)
        .map(|line| Ok(fields::<2>(line)?[1] as u64))
        .collect::<Result<_>>()?;
    let stage = |i: usize| median(sums.values().map(|x| x[i]).collect());
    Ok((
        Case {
            worlds: n,
            graph: median(intact)?,
            stages: [stage(0)?, stage(1)?],
        },
        allocated,
    ))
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
            for item in fs::read_dir(dir)? {
                let case = item?.path();
                if !case.is_dir() {
                    continue;
                }
                let (data, used) = sample(&case, plan)?;
                let config = (Device::read(&case)?, used);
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
        let (device, used) = machine.ok_or("missing stage profiles")?;
        Ok(Self {
            device,
            plan,
            used,
            cases,
        })
    }

    pub fn check(&self, base: &Self) -> Result<()> {
        if self.device != base.device
            || self.cases.len() != base.cases.len()
            || self
                .cases
                .iter()
                .any(|(key, c)| base.cases.get(key).is_none_or(|b| b.worlds != c.worlds))
        {
            return Err("tuning workload changed".into());
        }
        Ok(())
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
            let cost = |x: &Case| stage.map_or(x.graph, |i| x.stages[i]);
            let ratio = cost(c) / cost(b);
            worst = worst.max(ratio);
            logs += ratio.ln();
        }
        ((logs / self.cases.len() as f64).exp(), worst)
    }
}
