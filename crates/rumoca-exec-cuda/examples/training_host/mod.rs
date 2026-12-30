// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Fail closed before trying a large page-locked archive. The driver is the
//! final authority because concurrent users can consume memory after a check.

use super::Result;
use std::{
    fs,
    path::{Component, Path},
};

pub(crate) const STRIDE: &str = "mapped_replay_bytes_per_world";

const RESERVE: u64 = 2 << 30;

/// Require a representable, nonempty host allocation in both consumers.
pub(crate) fn allocation(stride: u64, worlds: u64) -> Option<u64> {
    stride
        .checked_mul(worlds)
        .filter(|&n| n > 0 && n <= isize::MAX as u64)
}

fn available(text: &str) -> Result<u64> {
    let mut fields = text
        .lines()
        .find_map(|line| line.strip_prefix("MemAvailable:"))
        .ok_or("missing MemAvailable")?
        .split_whitespace();
    let kb = fields
        .next()
        .ok_or("missing MemAvailable value")?
        .parse::<u64>()?;
    if fields.next() != Some("kB") || fields.next().is_some() {
        return Err("invalid MemAvailable units".into());
    }
    kb.checked_mul(1024)
        .ok_or_else(|| "MemAvailable overflow".into())
}

fn remaining(limit: &str, current: u64) -> Result<u64> {
    match limit.trim() {
        "max" => Ok(u64::MAX),
        value => Ok(value.parse::<u64>()?.saturating_sub(current)),
    }
}

fn group_limit(relative: &Path) -> Result<u64> {
    let dir = Path::new("/sys/fs/cgroup").join(relative);
    if !dir.join("memory.current").try_exists()? {
        // The root and ancestors with no memory controller have no limit.
        if !dir.join("cgroup.procs").try_exists()? || dir.join("memory.max").try_exists()? {
            return Err("cannot determine host memory limits".into());
        }
        return Ok(u64::MAX);
    }
    let current = fs::read_to_string(dir.join("memory.current"))?
        .trim()
        .parse()?;
    let hard = remaining(&fs::read_to_string(dir.join("memory.max"))?, current)?;
    let high = remaining(&fs::read_to_string(dir.join("memory.high"))?, current)?;
    Ok(hard.min(high))
}

fn headroom(hierarchy: &str, mut bytes: u64, limit: impl Fn(&Path) -> Result<u64>) -> Result<u64> {
    let group = hierarchy
        .lines()
        .find_map(|line| line.strip_prefix("0::/"))
        .ok_or("mapped replay requires a readable cgroup v2 hierarchy")?;
    let relative = Path::new(group);
    if relative
        .components()
        .any(|item| !matches!(item, Component::Normal(_)))
    {
        return Err("invalid cgroup path".into());
    }
    for ancestor in relative.ancestors() {
        bytes = bytes.min(limit(ancestor)?);
    }
    Ok(bytes)
}

fn allowance(free: u64) -> u64 {
    (free / 2).min(free.saturating_sub(RESERVE))
}

/// The selector and live allocator must enforce the same headroom.
pub(crate) fn budget() -> Result<u64> {
    let available = available(&fs::read_to_string("/proc/meminfo")?)?;
    let free = headroom(
        &fs::read_to_string("/proc/self/cgroup")?,
        available,
        group_limit,
    )?;
    Ok(allowance(free))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn respects_units_and_memory_pressure() -> Result<()> {
        assert_eq!(available("MemFree: 2 kB\nMemAvailable:  5 kB\n")?, 5120);
        assert!(available("MemAvailable: 2 MB").is_err());
        assert!(available("MemAvailable: 18446744073709551615 kB").is_err());
        assert_eq!(remaining("max\n", 2)?, u64::MAX);
        assert_eq!(remaining("4", 3)?, 1);
        assert_eq!(remaining("3", 4)?, 0);
        assert!(remaining("unknown", 0).is_err());
        Ok(())
    }

    #[test]
    fn restrictive_ancestor_and_system_pressure_both_apply() -> Result<()> {
        let group = "0::/app/work\n";
        let limits = |dir: &Path| -> Result<u64> {
            match dir.to_str() {
                Some("app/work") => Ok(1000),
                Some("app") => Ok(500),
                Some("") => Ok(u64::MAX),
                _ => Err("unknown group".into()),
            }
        };
        assert_eq!(headroom(group, 2000, limits)?, 500);
        assert_eq!(headroom(group, 200, limits)?, 200);
        assert_eq!(headroom("0::/\n", 800, limits)?, 800);
        assert!(headroom("0::/other\n", 800, limits).is_err());
        assert!(headroom("0::/../bad\n", 800, |_| Ok(1000)).is_err());
        assert!(headroom("1:memory:/app\n", 800, |_| Ok(1000)).is_err());
        Ok(())
    }

    #[test]
    fn leaves_two_gib_and_at_least_half_available() {
        assert_eq!(allowance(1), 0);
        assert_eq!(allowance(RESERVE), 0);
        assert_eq!(allowance(RESERVE + 1), 1);
        assert_eq!(allowance(4 * RESERVE), 2 * RESERVE);
    }
}
