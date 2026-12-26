// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Detect per-core geometry rather than dividing a whole socket's cache size by its core count.

use super::Result;
use std::{
    collections::BTreeSet,
    fs::{self, File},
    io::Write,
    path::Path,
    process::Command,
};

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

fn ids(text: &str) -> Result<Vec<usize>> {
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

fn detect(id: usize) -> Result<Cpu> {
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

fn selection(allowed: &[usize], requested: Option<&str>) -> Result<Vec<usize>> {
    let selected = match requested {
        Some(list) => ids(list)?,
        None => vec![*allowed.first().ok_or("empty affinity mask")?],
    };
    if selected.is_empty() || selected.iter().any(|id| !allowed.contains(id)) {
        return Err("requested CPU outside process affinity".into());
    }
    Ok(selected)
}

pub(crate) fn record(requested: Option<&str>) -> Result<Vec<Cpu>> {
    let status = fs::read_to_string("/proc/thread-self/status")?;
    let allowed = status
        .lines()
        .find_map(|l| l.strip_prefix("Cpus_allowed_list:"))
        .ok_or("missing CPU affinity")?;
    let cpus = selection(&ids(allowed)?, requested)?
        .into_iter()
        .map(detect)
        .collect::<Result<Vec<_>>>()?;
    check(&cpus)?;
    let mut topo = File::create_new("topology.tsv")?;
    writeln!(topo, "cpu\tsiblings\tline\tl1d\tl2\tl3\tdomain")?;
    for c in &cpus {
        writeln!(
            topo,
            "{}\t{}\t{}\t{}\t{}\t{}\t{}",
            c.id, c.siblings, c.line, c.l1, c.l2, c.l3, c.domain
        )?;
    }
    let info = fs::read_to_string("/proc/cpuinfo")?;
    let info = info
        .split("\n\n")
        .next()
        .unwrap_or("")
        .lines()
        .filter(|l| {
            [
                "model name",
                "vendor_id",
                "cpu family",
                "stepping",
                "microcode",
                "flags",
            ]
            .iter()
            .any(|p| l.starts_with(p))
        })
        .collect::<Vec<_>>()
        .join("\n");
    fs::write("cpu.txt", info)?;
    Ok(cpus)
}

fn check(cpus: &[Cpu]) -> Result<()> {
    let first = cpus.first().ok_or("empty CPU profile")?;
    let mut seen = BTreeSet::new();
    for c in cpus {
        if !seen.insert(c.siblings.as_str()) {
            return Err("select one logical CPU per physical core".into());
        }
        if c.line != first.line || c.l1 != first.l1 || c.l2 != first.l2 || c.l3 != first.l3 {
            return Err("profile unlike cache geometries separately".into());
        }
    }
    Ok(())
}

pub(crate) fn read(input: &Path) -> Result<Vec<Cpu>> {
    let mut result = Vec::new();
    for line in fs::read_to_string(input.join("topology.tsv"))?
        .lines()
        .skip(1)
    {
        let fields = line.split('\t').collect::<Vec<_>>();
        let [id, siblings, line, l1, l2, l3, domain] = fields.as_slice() else {
            return Err("invalid topology row".into());
        };
        let cpu = Cpu {
            id: id.parse()?,
            siblings: siblings.to_string(),
            line: line.parse()?,
            l1: l1.parse()?,
            l2: l2.parse()?,
            l3: l3.parse()?,
            domain: domain.to_string(),
        };
        if !(8..=1024).contains(&cpu.line)
            || !cpu.line.is_power_of_two()
            || cpu.l1 == 0
            || cpu.l2 == 0
            || cpu.l3 == 0
            || !ids(&cpu.domain)?.contains(&cpu.id)
        {
            return Err("invalid cache geometry".into());
        }
        result.push(cpu);
    }
    check(&result)?;
    Ok(result)
}

pub(crate) fn pin(id: usize) -> Result<()> {
    let thread = fs::read_link("/proc/thread-self")?;
    let tid = thread
        .file_name()
        .ok_or("missing Linux thread identifier")?;
    let status = Command::new("taskset")
        .args(["-pc", &id.to_string()])
        .arg(tid)
        .output()?;
    if !status.status.success() {
        return Err(format!("pinning CPU {id} failed").into());
    }
    Ok(())
}

pub(crate) fn groups(cpus: &[Cpu]) -> Vec<Vec<Cpu>> {
    let mut groups = cpus.iter().cloned().map(|c| vec![c]).collect::<Vec<_>>();
    let first = &cpus[0];
    let same = cpus
        .iter()
        .filter(|c| c.domain == first.domain)
        .cloned()
        .collect::<Vec<_>>();
    let mut candidates = vec![same.iter().take(2).cloned().collect(), same, cpus.to_vec()];
    if let Some(other) = cpus.iter().find(|c| c.domain != first.domain) {
        candidates.push(vec![first.clone(), other.clone()]);
    }
    for group in candidates {
        if group.len() > 1 && !groups.contains(&group) {
            groups.push(group);
        }
    }
    groups
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn affinity_cannot_expand_or_double_count() {
        assert_eq!(ids("16-17,12-13").unwrap(), [12, 13, 16, 17]);
        for bad in ["", "12,12", "12-11", "8-99999999"] {
            assert!(ids(bad).is_err());
        }
        assert!(selection(&[12, 13], Some("10-13")).is_err());
        assert_eq!(selection(&[12, 15], None).unwrap(), [12]);
        assert_eq!(bytes("32768K").unwrap(), 32 * 1024 * 1024);
    }
}
