// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Detect per-core geometry rather than dividing a whole socket's cache size by its core count.

use super::Result;
use std::{collections::BTreeSet, fs, path::Path};

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Cpu {
    pub id: usize,
    pub siblings: String,
    pub line: usize,
    pub l1: usize,
    pub l2: usize,
    pub l3: usize,
    pub domain: String,
}

pub(crate) fn ids(text: &str) -> Result<Vec<usize>> {
    let mut result = BTreeSet::new();
    for s in text.trim().split(',') {
        let (a, b) = s.split_once('-').unwrap_or((s, s));
        let (a, b) = (a.parse::<usize>()?, b.parse::<usize>()?);
        if a > b || b >= 65536 {
            return Err("invalid CPU range".into());
        }
        for id in a..=b {
            if !result.insert(id) {
                return Err("duplicate logical CPU".into());
            }
        }
    }
    Ok(result.into_iter().collect())
}

fn text(path: &Path, field: &str) -> Result<String> {
    Ok(fs::read_to_string(path.join(field))?.trim().to_owned())
}

fn bytes(size: &str) -> Result<usize> {
    for (unit, multiplier) in [("K", 1024), ("M", 1048576), ("", 1)] {
        if let Some(digits) = size.strip_suffix(unit) {
            return digits
                .parse::<usize>()?
                .checked_mul(multiplier)
                .ok_or_else(|| "invalid cache size".into());
        }
    }
    Err("unrecognized cache units".into())
}

pub(crate) fn detect(id: usize) -> Result<Cpu> {
    let path = Path::new("/sys/devices/system/cpu").join(format!("cpu{id}"));
    let siblings = text(&path, "topology/thread_siblings_list")?;
    let mut sizes = [0; 3];
    let mut domain = String::new();
    let mut line = 0;
    for entry in fs::read_dir(path.join("cache"))? {
        let dir = entry?.path();
        if !dir.join("type").is_file() || text(&dir, "type")? == "Instruction" {
            continue;
        }
        let level = text(&dir, "level")?.parse::<usize>()?;
        if !(1..=3).contains(&level) {
            continue;
        }
        let shared = text(&dir, "shared_cpu_list")?;
        if level == 3 {
            domain = shared;
        } else if ids(&shared)? != ids(&siblings)? {
            return Err(
                format!("CPU {id} L{level} shared among physical cores is unsupported").into(),
            );
        }
        sizes[level - 1] = bytes(&text(&dir, "size")?)?;
        let current = text(&dir, "coherency_line_size")?.parse()?;
        if line != 0 && line != current {
            return Err("inconsistent cache line sizes".into());
        }
        line = current;
    }
    if sizes.contains(&0) || line < 8 || !(line as usize).is_power_of_two() || line > 1024 {
        return Err(format!("incomplete cache geometry for CPU {id}").into());
    }
    Ok(Cpu {
        id,
        siblings,
        line,
        l1: sizes[0],
        l2: sizes[1],
        l3: sizes[2],
        domain,
    })
}

pub(crate) fn allowed() -> Result<Vec<usize>> {
    let status = fs::read_to_string("/proc/thread-self/status")?;
    let allowed = status
        .lines()
        .find_map(|l| l.strip_prefix("Cpus_allowed_list:"))
        .ok_or("missing CPU affinity")?;
    ids(allowed)
}

#[cfg(test)]
mod tests {
    #[test]
    fn parses_cache_capacity() {
        assert_eq!(super::bytes("32768K").unwrap(), 32 * 1024 * 1024);
    }
}
