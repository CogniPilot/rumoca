// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Shape-preserving alternatives for independent linear kernels. This module
//! receives an ownership proof from the launch builder, never from the target.

mod target;

use crate::{Result, resident_limits::config};
use rumoca_exec_cuda::{CUfunction, CudaDriver, CudaKernelResources};
use rumoca_pass_schedule::worksharing::grid::{Domain, Partition};
use std::{
    collections::BTreeMap,
    fs,
    sync::{Mutex, OnceLock},
};
use target::{Device, Target};

#[derive(Clone, Copy)]
struct Candidate {
    partition: Partition,
    resident: u32,
}

struct Map {
    domain: Domain,
    baseline: u32,
    resources: CudaKernelResources,
    choices: Vec<Candidate>,
}

impl Map {
    fn load(
        driver: &CudaDriver,
        function: CUfunction,
        domain: Domain,
        baseline: u32,
        device: &Device,
    ) -> Result<Self> {
        let resources = driver.kernel_resources(function)?;
        let mut choices = Vec::new();
        for partition in domain.candidates(device.warp, resources.max_threads_per_block) {
            let blocks = driver.resident_blocks(function, partition.threads())?;
            let resident = u32::try_from(blocks / u64::from(device.sms))?;
            if resident != 0 {
                choices.push(Candidate {
                    partition,
                    resident,
                });
            }
        }
        Ok(Self {
            domain,
            baseline,
            resources,
            choices,
        })
    }

    fn find(&self, threads: u32) -> Option<Candidate> {
        self.choices
            .iter()
            .copied()
            .find(|c| c.partition.threads() == threads)
    }

    fn select(&self, target: Option<&Target>, symbol: &str) -> Result<Partition> {
        let cfg = config();
        let reference = self
            .find(self.baseline)
            .ok_or("baseline map width unavailable")?;
        if let Some(target) = target {
            let rules = target.rules(cfg.atomic_scatter)?;
            if let Some(rule) = rules.get(symbol) {
                return Ok(rule.apply(self)?.partition);
            }
        }
        let trial = cfg
            .probe_map_threads
            .and_then(|width| self.find(width.get()));
        Ok(trial.unwrap_or(reference).partition)
    }

    fn record(&self, device: &Device, symbol: &str, worlds: u32, selected: Partition) -> String {
        let cfg = config();
        let mode = if cfg.atomic_scatter {
            "nondeterministic"
        } else {
            "deterministic"
        };
        let pid = std::process::id();
        let attrs = self.resources;
        let options = self
            .choices
            .iter()
            .map(|c| format!("{}:{}", c.partition.threads(), c.resident))
            .collect::<Vec<_>>()
            .join(",");
        format!(
            "map_v1\t{mode}\t{symbol}\t{worlds}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{options}\t{pid}",
            device.major,
            device.minor,
            device.sms,
            device.warp,
            self.domain.teams(),
            self.baseline,
            selected.threads(),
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
    if !cfg.profile_maps && cfg.map_target.is_none() {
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
        if seen.is_empty() {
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
        domain: Domain,
        worlds: u32,
        baseline: u32,
    ) -> Result<Partition> {
        let (major, minor) = driver.compute_capability()?;
        let device = Device {
            major,
            minor,
            sms: driver.multiprocessor_count()?,
            warp: driver.sm_limits()?.warp_size,
        };
        if device.sms == 0
            || config().worlds != worlds
            || self.target.as_ref().is_some_and(|t| t.device != device)
        {
            return Err("wrong device or world count for this map target".into());
        }
        let map = Map::load(driver, function, domain, baseline, &device)?;
        let selected = map.select(self.target.as_ref(), symbol)?;
        let record = map.record(&device, symbol, worlds, selected);
        let mut seen = self.seen.lock().map_err(|_| "map log poisoned")?;
        if let Some(previous) = seen.get(symbol) {
            if previous != &record {
                return Err(format!("ambiguous launch contract for {symbol}").into());
            }
        } else {
            if config().profile_maps {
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
    let domain = Domain::new(worlds, items, 1).ok_or("invalid scalar map extent")?;
    match RUN.get() {
        Some(run) => run.select(driver, function, symbol, domain, worlds, baseline),
        None => Ok(domain
            .partition(baseline)
            .ok_or("invalid scalar map width")?),
    }
}
