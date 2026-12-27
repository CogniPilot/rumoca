// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! The file can select a member of the admitted set, never define a new launch.

use super::{Candidate, Map};
use crate::Result;
use serde::Deserialize;
use std::collections::BTreeMap;

#[derive(Debug, Deserialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub(super) struct Device {
    pub major: u32,
    pub minor: u32,
    pub sms: u32,
    pub warp: u32,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct Target {
    pub device: Device,
    pub worlds: u32,
    pub deterministic: Option<Rules>,
    pub nondeterministic: Option<Rules>,
}

pub(super) type Rules = BTreeMap<String, Rule>;

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct Rule {
    threads: u32,
    teams: u32,
    baseline: u32,
    registers: u32,
    local: u32,
    shared: u32,
    resident: u32,
}

impl Target {
    pub(super) fn rules(&self, atomic: bool) -> Result<&Rules> {
        let rules = if atomic {
            &self.nondeterministic
        } else {
            &self.deterministic
        };
        rules
            .as_ref()
            .ok_or_else(|| "map target lacks the requested reduction mode".into())
    }
}

impl Rule {
    pub(super) fn apply(&self, map: &Map) -> Result<Candidate> {
        let Some(selected) = map.find(self.threads) else {
            return Err("map width unavailable on this kernel".into());
        };
        let attrs = &map.resources;
        let same = self.teams == map.domain.teams()
            && self.baseline == map.baseline
            && self.registers == attrs.registers_per_thread
            && self.local == attrs.local_bytes_per_thread
            && self.shared == attrs.shared_bytes_per_block
            && self.resident == selected.resident;
        if !same {
            return Err("map shape or compiled resource usage changed, recalibrate".into());
        }
        Ok(selected)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_exec_cuda::CudaKernelResources;
    use rumoca_pass_schedule::worksharing::grid::Domain;

    const INPUT: &str = r#"
worlds = 5
device = { major = 8, minor = 0, sms = 3, warp = 32 }
[deterministic]
First = { teams = 15, baseline = 128, threads = 64, registers = 22, local = 0, shared = 64, resident = 3 }
"#;

    fn fixture() -> Map {
        let domain = Domain::new(5, 3, 1).unwrap();
        Map {
            domain,
            baseline: 128,
            resources: CudaKernelResources {
                max_threads_per_block: 128,
                registers_per_thread: 22,
                shared_bytes_per_block: 64,
                local_bytes_per_thread: 0,
                max_dynamic_shared_bytes: 0,
            },
            choices: domain
                .candidates(32, 128)
                .map(|partition| Candidate {
                    partition,
                    resident: 3,
                })
                .collect(),
        }
    }

    #[test]
    fn mode_and_loaded_image_constrain_a_request() {
        let target: Target = toml::from_str(INPUT).unwrap();
        assert!(target.rules(true).is_err());
        let rule = &target.rules(false).unwrap()["First"];
        let mut map = fixture();
        assert_eq!(rule.apply(&map).unwrap().partition.threads(), 64);
        map.resources.registers_per_thread += 1;
        assert!(rule.apply(&map).is_err());
        assert!(toml::from_str::<Target>(&format!("grid = 1\n{INPUT}")).is_err());
    }

    #[test]
    fn target_cannot_create_or_repartition_logical_work() {
        for bad in [
            "threads = 33",
            "threads = 0",
            "threads = 256",
            "threads = 64, grid = 1",
        ] {
            let parsed = toml::from_str::<Target>(&INPUT.replace("threads = 64", bad));
            if let Ok(target) = parsed {
                assert!(
                    target.rules(false).unwrap()["First"]
                        .apply(&fixture())
                        .is_err()
                );
            }
        }
        let mut map = fixture();
        map.domain = Domain::new(5, 4, 1).unwrap();
        let target: Target = toml::from_str(INPUT).unwrap();
        assert!(target.rules(false).unwrap()["First"].apply(&map).is_err());
    }
}
