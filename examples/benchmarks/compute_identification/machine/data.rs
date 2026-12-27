// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Reconstruct the registered grid and reject incomplete or duplicated cells before fitting.

use super::{
    Result, cases,
    topology::{self, Cpu},
};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    path::Path,
};

pub(crate) const CACHE: [&str; 3] = ["chase", "stream", "strided"];
pub(crate) const LINKS: [&str; 4] = ["upload", "download", "pinned_upload", "pinned_download"];

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) struct Cell {
    pub kind: String,
    pub cpu: usize,
    pub workers: Vec<usize>,
    pub bytes: usize,
    pub depth: usize,
}

impl Cell {
    pub fn new(kind: &str, cpu: usize, bytes: usize, depth: usize) -> Self {
        Self {
            kind: kind.to_owned(),
            cpu,
            workers: vec![cpu],
            bytes,
            depth,
        }
    }
    pub fn mask(&self) -> String {
        self.workers
            .iter()
            .map(ToString::to_string)
            .collect::<Vec<_>>()
            .join(",")
    }
    pub fn split(&self) -> cases::Split {
        cases::split(self.bytes)
    }
}

#[derive(Clone, Debug)]
pub(crate) struct Sample {
    pub cell: Cell,
    pub ns: f64,
    pub mad: f64,
    pub repeats: Vec<f64>,
}

pub(crate) struct Data {
    pub cpus: Vec<Cpu>,
    pub device: BTreeMap<String, usize>,
    pub rows: Vec<Sample>,
}

fn parameters(path: &Path) -> Result<BTreeMap<String, usize>> {
    let mut result = BTreeMap::new();
    for line in fs::read_to_string(path)?.lines() {
        let (key, value) = line
            .split_once('\t')
            .ok_or("missing measurement parameter")?;
        if result.insert(key.to_owned(), value.parse()?).is_some() {
            return Err("duplicate measurement parameter".into());
        }
    }
    Ok(result)
}

fn expected(cpus: &[Cpu], cuda: bool) -> BTreeSet<Cell> {
    let mut result = BTreeSet::new();
    for group in topology::groups(cpus) {
        let workers = group.iter().map(|c| c.id).collect::<Vec<_>>();
        for cpu in &group {
            for bytes in cases::walks(group.len()) {
                for kind in CACHE {
                    let mut key = Cell::new(kind, cpu.id, bytes, 0);
                    key.workers = workers.clone();
                    result.insert(key);
                }
            }
        }
    }
    let id = cpus[0].id;
    for (n, depth) in cases::maps() {
        result.insert(Cell::new("cpu_map", id, n * 8, depth));
        if cuda {
            result.insert(Cell::new("gpu_map", id, n * 8, depth));
        }
    }
    if cuda {
        for kind in LINKS {
            for n in cases::transfers() {
                result.insert(Cell::new(kind, id, n, 0));
            }
        }
    }
    result
}

pub(crate) fn median(mut ns: Vec<f64>) -> f64 {
    ns.sort_by(f64::total_cmp);
    (ns[ns.len() / 2] + ns[(ns.len() - 1) / 2]) * 0.5
}

fn samples(raw: &str, mut grid: BTreeSet<Cell>, rounds: usize) -> Result<Vec<Sample>> {
    let mut groups = BTreeMap::<Cell, BTreeMap<usize, f64>>::new();
    let mut lines = raw.lines();
    if lines.next() != Some("kind\tcpu\tworkers\tbytes\tdepth\tround\toperations\telapsed_ns") {
        return Err("unsupported machine measurement schema".into());
    }
    for line in lines {
        let fields = line.split('\t').collect::<Vec<_>>();
        let [kind, id, workers, bytes, depth, r, ops, elapsed] = fields.as_slice() else {
            return Err("corrupt timing".into());
        };
        let cell = Cell {
            kind: kind.to_string(),
            cpu: id.parse()?,
            workers: workers
                .split(',')
                .map(str::parse)
                .collect::<std::result::Result<Vec<_>, _>>()?,
            bytes: bytes.parse()?,
            depth: depth.parse()?,
        };
        if !grid.contains(&cell) {
            return Err(format!("unexpected timing {cell:?}").into());
        }
        let round = r.parse::<usize>()?;
        let count = ops.parse::<u64>()?;
        let ticks = elapsed.parse::<u64>()?;
        if count == 0 || ticks == 0 || !(1..=rounds).contains(&round) {
            return Err("invalid timing sample".into());
        }
        if groups
            .entry(cell)
            .or_default()
            .insert(round, ticks as f64 / count as f64)
            .is_some()
        {
            return Err("duplicate timing sample".into());
        }
    }
    let mut result = Vec::new();
    for (cell, times) in groups {
        grid.remove(&cell);
        if times.len() != rounds {
            return Err(format!("missing repeats for {cell:?}").into());
        }
        let ns = median(times.values().copied().collect());
        let mad = median(times.values().map(|x| (x - ns).abs()).collect());
        result.push(Sample {
            cell,
            ns,
            mad,
            repeats: times.into_values().collect(),
        });
    }
    if let Some(first) = grid.first() {
        return Err(format!("missing timing cell {first:?}").into());
    }
    Ok(result)
}

impl Data {
    pub fn read(dir: &Path) -> Result<Self> {
        let cpus = topology::read(dir)?;
        let meta = fs::read_to_string(dir.join("complete.tsv"))?;
        let parts = meta.lines().collect::<Vec<_>>();
        let [version, n, cuda] = parts.as_slice() else {
            return Err("incomplete acquisition".into());
        };
        if *version != "version\t1" {
            return Err("unknown acquisition version".into());
        }
        let rounds = n
            .strip_prefix("repeats\t")
            .ok_or("missing repeats")?
            .parse::<usize>()?;
        if !(3..=99).contains(&rounds) {
            return Err("invalid repeat count".into());
        }
        let cuda = cuda
            .strip_prefix("cuda\t")
            .ok_or("missing device mode")?
            .parse::<bool>()?;
        let device = if cuda {
            parameters(&dir.join("accelerator.tsv"))?
        } else {
            BTreeMap::new()
        };
        if cuda
            && ["resident", "l2", "sm"]
                .iter()
                .any(|key| device.get(*key).is_none_or(|&v| v == 0))
        {
            return Err("incomplete accelerator metadata".into());
        }
        let raw = fs::read_to_string(dir.join("measurements.tsv"))?;
        let rows = samples(&raw, expected(&cpus, cuda), rounds)?;
        Ok(Self { cpus, device, rows })
    }

    pub fn cpu(&self, id: usize) -> &Cpu {
        self.cpus
            .iter()
            .find(|c| c.id == id)
            .expect("validated processor")
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn skipped_repeated_and_nonpositive_measurements_fail() {
        let header = "kind\tcpu\tworkers\tbytes\tdepth\tround\toperations\telapsed_ns\n";
        let row = "chase\t1\t1\t64\t0\t1\t2\t20\n";
        let parse = |s: &str| {
            samples(
                &format!("{header}{s}"),
                [Cell::new("chase", 1, 64, 0)].into(),
                1,
            )
        };
        assert_eq!(parse(row).unwrap()[0].ns, 10.);
        assert!(parse("").is_err());
        assert!(parse(&row.repeat(2)).is_err());
        assert!(parse(&row.replace("20", "0")).is_err());
        assert!(parse(&row.replace("64", "32")).is_err());
    }
}
