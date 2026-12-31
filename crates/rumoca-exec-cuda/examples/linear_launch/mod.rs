// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Shape-preserving alternatives for independent linear kernels. This module
//! receives an ownership proof from the launch builder, never from the target.

mod target;

use crate::{Result, resident_limits::config};
use rumoca_exec_cuda::{CUfunction, CudaDriver, CudaKernelResources};
use rumoca_phase_schedule::worksharing::{
    cyclic::Cyclic,
    grid::{Domain, Partition},
};
use std::{
    collections::BTreeMap,
    fs,
    sync::{Mutex, OnceLock},
};
use target::{Device, Target};

#[derive(Clone, Copy)]
pub(crate) struct Candidate {
    pub(crate) coordinate: u32,
    partition: Partition,
    resident: u32,
}

#[derive(Clone, Copy)]
pub(crate) struct Request {
    domain: Domain,
    worlds: u32,
    baseline: u32,
    cyclic: Option<Cyclic>,
}

impl From<(Cyclic, u32)> for Request {
    fn from((grid, baseline): (Cyclic, u32)) -> Self {
        Self {
            domain: grid.domain(),
            worlds: grid.instances(),
            baseline,
            cyclic: Some(grid),
        }
    }
}

impl Request {
    fn profiles(self) -> bool {
        if self.cyclic.is_some() {
            config().profile_groups
        } else {
            config().profile_maps
        }
    }

    fn admission(self, coordinate: u32) -> Option<Partition> {
        if let Some(grid) = self.cyclic {
            return grid.assign(coordinate).map(|a| a.partition());
        }
        self.domain.partition(coordinate)
    }
}

struct Map {
    grid: Request,
    resources: CudaKernelResources,
    choices: Vec<Candidate>,
}

impl Map {
    fn load(
        driver: &CudaDriver,
        function: CUfunction,
        grid: Request,
        device: &Device,
    ) -> Result<Self> {
        let resources = driver.kernel_resources(function)?;
        let capacity = |threads| -> Result<u32> {
            let blocks = driver.resident_blocks(function, threads)?;
            Ok(u32::try_from(blocks / u64::from(device.sms))?)
        };
        let choices = if let Some(groups) = grid.cyclic {
            if groups.block() > resources.max_threads_per_block
                || groups.group_lanes() != device.warp
            {
                return Err("incompatible cyclic launch".into());
            }
            let resident = capacity(groups.block())?;
            if resident == 0 {
                return Err("no resident cyclic block".into());
            }
            (1..=groups.maximum())
                .filter_map(|coordinate| {
                    Some(Candidate {
                        partition: grid.admission(coordinate)?,
                        resident,
                        coordinate,
                    })
                })
                .collect()
        } else {
            let options = grid
                .domain
                .candidates(device.warp, resources.max_threads_per_block);
            Self::resident_partitions(options, capacity)?
        };
        Ok(Self {
            grid,
            resources,
            choices,
        })
    }

    fn resident_partitions(
        options: impl Iterator<Item = Partition>,
        capacity: impl Fn(u32) -> Result<u32>,
    ) -> Result<Vec<Candidate>> {
        let mut choices = Vec::new();
        for partition in options {
            let coordinate = partition.threads();
            let resident = capacity(coordinate)?;
            if resident != 0 {
                choices.push(Candidate {
                    partition,
                    resident,
                    coordinate,
                });
            }
        }
        Ok(choices)
    }

    fn find(&self, coordinate: u32) -> Option<Candidate> {
        self.choices
            .iter()
            .copied()
            .find(|c| c.coordinate == coordinate)
    }

    fn select(&self, target: Option<&Target>, symbol: &str) -> Result<Candidate> {
        let cfg = config();
        let reference = self
            .find(self.grid.baseline)
            .ok_or("baseline map width unavailable")?;
        if let Some(target) = target {
            let rules = target.rules(cfg.atomic_scatter)?;
            if let Some(rule) = rules.get(symbol) {
                return rule.apply(self);
            }
        }
        let trial = if self.grid.cyclic.is_some() {
            cfg.probe_map_groups
        } else {
            cfg.probe_map_threads
        };
        Ok(trial.and_then(|n| self.find(n.get())).unwrap_or(reference))
    }

    fn record(&self, device: &Device, symbol: &str, selected: Candidate) -> String {
        let cfg = config();
        let mode = if cfg.atomic_scatter {
            "nondeterministic"
        } else {
            "deterministic"
        };
        let pid = std::process::id();
        let worlds = self.grid.worlds;
        let suffix = self.grid.cyclic.map_or_else(String::new, |c| {
            format!("\t{}\t{}", c.block(), c.domain().team_size())
        });
        let kind = if self.grid.cyclic.is_some() {
            "groups_v1"
        } else {
            "map_v1"
        };
        let attrs = self.resources;
        let options = self
            .choices
            .iter()
            .map(|c| format!("{}:{}", c.coordinate, c.resident))
            .collect::<Vec<_>>()
            .join(",");
        format!(
            "{kind}\t{mode}\t{symbol}\t{worlds}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{options}\t{pid}{suffix}",
            device.major,
            device.minor,
            device.sms,
            device.warp,
            self.grid.domain.teams(),
            self.grid.baseline,
            selected.coordinate,
            attrs.registers_per_thread,
            attrs.local_bytes_per_thread,
            attrs.shared_bytes_per_block
        )
    }
}

#[derive(Default)]
struct Run {
    target: Option<Target>,
    seen: Mutex<BTreeMap<String, String>>,
}

static RUN: OnceLock<Run> = OnceLock::new();

/// One replay process has a single reduction mode and rollout width.
pub(crate) fn replay(run: impl FnOnce() -> Result<()>) -> Result<()> {
    let cfg = config();
    if !cfg.profile_maps && !cfg.profile_groups && cfg.map_target.is_none() {
        return run();
    }
    let mut state = Run::default();
    if let Some(path) = &cfg.map_target {
        let target: Target = toml::from_str(&fs::read_to_string(path)?)?;
        if target.worlds != cfg.worlds {
            return Err("wrong world count for this map target".into());
        }
        target.rules(cfg.atomic_scatter)?;
        state.target = Some(target);
    }
    RUN.set(state).map_err(|_| "map replay already active")?;
    run()?;
    RUN.get().ok_or("map replay state missing")?.verify()
}

impl Run {
    fn verify(&self) -> Result<()> {
        let seen = self.seen.lock().map_err(|_| "map log poisoned")?;
        if seen.is_empty() && (config().profile_maps || config().profile_groups) {
            return Err("no eligible maps ran".into());
        }
        if let Some(target) = &self.target {
            let rules = target.rules(config().atomic_scatter)?;
            if let Some(symbol) = rules.keys().find(|key| !seen.contains_key(key.as_str())) {
                return Err(format!("map target refers to an ineligible kernel {symbol}").into());
            }
        }
        Ok(())
    }

    fn select(
        &self,
        driver: &CudaDriver,
        function: CUfunction,
        symbol: &str,
        grid: Request,
    ) -> Result<Candidate> {
        let (major, minor) = driver.compute_capability()?;
        let device = Device {
            major,
            minor,
            sms: driver.multiprocessor_count()?,
            warp: driver.sm_limits()?.warp_size,
        };
        if device.sms == 0
            || config().worlds != grid.worlds
            || self.target.as_ref().is_some_and(|t| t.device != device)
        {
            return Err("wrong device or world count for this map target".into());
        }
        let map = Map::load(driver, function, grid, &device)?;
        let selected = map.select(self.target.as_ref(), symbol)?;
        let record = map.record(&device, symbol, selected);
        let mut seen = self.seen.lock().map_err(|_| "map log poisoned")?;
        if let Some(previous) = seen.get(symbol) {
            if previous != &record {
                return Err(format!("ambiguous launch contract for {symbol}").into());
            }
        } else {
            if grid.profiles() {
                println!("{record}");
            }
            seen.insert(symbol.to_owned(), record);
        }
        Ok(selected)
    }
}

/// Only for a guarded scalar ID and either disjoint writes or a scatter
/// whose unordered semantics the program already selected. No block-local
/// synchronization, block-indexed storage, or shared memory is permitted.
pub(crate) fn partition(
    driver: &CudaDriver,
    function: CUfunction,
    symbol: &str,
    worlds: u32,
    items: u32,
    baseline: u32,
) -> Result<Partition> {
    let cells = worlds
        .checked_mul(items)
        .ok_or("scalar map size overflow")?;
    batch_partition(driver, function, symbol, worlds, cells, baseline)
}

/// A guarded scalar map over the entire batch. A coefficient can visit
/// all worlds in sequence. Only its outer, independent output ID moves.
pub(crate) fn batch_partition(
    driver: &CudaDriver,
    function: CUfunction,
    symbol: &str,
    worlds: u32,
    cells: u32,
    baseline: u32,
) -> Result<Partition> {
    let domain = Domain::new(1, cells, 1).ok_or("invalid scalar map extent")?;
    let grid = Request {
        domain,
        worlds,
        baseline,
        cyclic: None,
    };
    Ok(choose(driver, function, symbol, grid)?.partition)
}

pub(crate) fn choose(
    driver: &CudaDriver,
    function: CUfunction,
    symbol: &str,
    grid: Request,
) -> Result<Candidate> {
    if let Some(run) = RUN.get() {
        let deployed = run
            .target
            .as_ref()
            .map(|t| t.rules(config().atomic_scatter))
            .transpose()?;
        if grid.profiles() || deployed.is_some_and(|r| r.contains_key(symbol)) {
            return run.select(driver, function, symbol, grid);
        }
    }
    Ok(Candidate {
        partition: grid
            .admission(grid.baseline)
            .ok_or("invalid original map launch")?,
        coordinate: grid.baseline,
        resident: 0,
    })
}
