// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Validate every timed interval before pooling repetitions within a workload.

pub(crate) use super::design::Work;
use super::{
    Result,
    design::{SHAPES, suite},
};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    path::Path,
};

#[derive(PartialEq, Eq, Clone, Copy, Debug, PartialOrd, Ord)]
pub enum Split {
    Fit,
    Validation,
    Test,
}

impl Work {
    pub fn split(self) -> Split {
        if matches!(self.groups, 7 | 8192) || matches!(self.points, 35 | 129) {
            Split::Test
        } else if self.groups == 257 || self.points == 31 {
            Split::Validation
        } else {
            Split::Fit
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct Layout {
    pub lanes: u32,
    pub threads: u32,
    pub resident: u32,
}

#[derive(Default)]
struct Samples {
    elapsed: BTreeMap<u32, f64>,
    copies: u32,
}

impl Samples {
    fn push(&mut self, round: u32, copies: u32, ns: &str, include: bool) -> Result<()> {
        if (self.copies != 0 && self.copies != copies) || copies == 0 {
            return Err("inconsistent launch counts".into());
        }
        self.copies = copies;
        // Never decode the test labels during model development.
        let time = if include {
            let total = ns.parse::<u64>()?;
            if total == 0 {
                return Err("CUDA event duration must be positive".into());
            }
            total as f64 / f64::from(copies)
        } else {
            f64::NAN
        };
        if self.elapsed.insert(round, time).is_some() {
            return Err("duplicate sample".into());
        }
        Ok(())
    }

    fn median(self, repeats: u32) -> Result<(f64, f64)> {
        if self.elapsed.len() != repeats as usize {
            return Err("incomplete repetitions".into());
        }
        let mut times = self.elapsed.into_values().collect::<Vec<_>>();
        times.sort_by(f64::total_cmp);
        Ok((
            0.5 * (times[(times.len() - 1) / 2] + times[times.len() / 2]),
            times.iter().sum::<f64>() * f64::from(self.copies),
        ))
    }
}

pub struct Observation {
    pub layout: Layout,
    pub ns: f64,
    pub acquisition_ns: f64,
}

pub type Experiments = BTreeMap<Work, Vec<Observation>>;
type Rows = BTreeMap<Work, BTreeMap<Layout, Samples>>;

#[derive(Default)]
struct Reader {
    rows: Rows,
    positions: BTreeSet<(Work, u32, u32)>,
}

impl Reader {
    fn ingest(&mut self, line: &str, repeats: u32, test: bool) -> Result<()> {
        let (columns, time) = line.rsplit_once('\t').ok_or("missing sample")?;
        let columns = columns
            .split('\t')
            .map(str::parse::<u32>)
            .collect::<std::result::Result<Vec<_>, _>>()?;
        let [
            groups,
            points,
            depth,
            lanes,
            threads,
            resident,
            round,
            position,
            copies,
        ] = columns[..]
        else {
            return Err("invalid measurement columns".into());
        };
        let work = Work {
            groups,
            points,
            depth,
        };
        let layout = Layout {
            lanes,
            threads,
            resident,
        };
        if !SHAPES.contains(&(lanes, threads))
            || resident == 0
            || work.groups > 8192
            || work.points > 256
            || copies as usize != work.copies()
            || round >= repeats
            || position as usize >= SHAPES.len()
            || !self.positions.insert((work, round, position))
        {
            return Err("invalid launch or duplicate acquisition position".into());
        }
        let samples = self
            .rows
            .entry(work)
            .or_default()
            .entry(layout)
            .or_default();
        samples.push(round, copies, time, test || work.split() != Split::Test)
    }

    fn finish(self, repeats: u32, test: bool) -> Result<Experiments> {
        let expected = suite();
        if self.rows.len() != expected.len() || expected.iter().any(|w| !self.rows.contains_key(w))
        {
            return Err("incomplete or unexpected calibration workloads".into());
        }
        let mut layouts = None;
        let mut groups = Experiments::new();
        for (work, values) in self.rows {
            let keys = values.keys().copied().collect::<Vec<_>>();
            if keys
                .iter()
                .map(|l| (l.lanes, l.threads))
                .ne(SHAPES.iter().copied())
                || layouts.get_or_insert_with(|| keys.clone()) != &keys
            {
                return Err(format!("schedule set changed for {work:?}").into());
            }
            let mut samples = Vec::new();
            for (layout, measurements) in values {
                let (ns, acquisition_ns) = measurements.median(repeats)?;
                samples.push(Observation {
                    layout,
                    ns,
                    acquisition_ns,
                });
            }
            if test || work.split() != Split::Test {
                groups.insert(work, samples);
            }
        }
        Ok(groups)
    }
}

pub fn read(path: &Path, repeats: u32, test: bool) -> Result<Experiments> {
    if !(3..=99).contains(&repeats) {
        return Err("invalid repeat count".into());
    }
    let data = fs::read_to_string(path.join("measurements.tsv"))?;
    let mut lines = data.lines();
    if lines.next()
        != Some(
            "groups\tpoints\tdepth\tlanes\tthreads\tresident\tround\tposition\tcopies\telapsed_ns",
        )
    {
        return Err("invalid measurement header".into());
    }
    let mut reader = Reader::default();
    for (i, line) in lines.enumerate() {
        reader
            .ingest(line, repeats, test)
            .map_err(|e| format!("measurement line {}: {e}", i + 2))?;
    }
    reader.finish(repeats, test)
}

pub fn parameters(path: &Path) -> Result<BTreeMap<String, f64>> {
    let mut out = BTreeMap::new();
    for line in fs::read_to_string(path)?.lines() {
        let (name, value) = line.split_once('\t').ok_or("invalid parameter")?;
        let value = value.parse::<f64>()?;
        if !value.is_finite() || out.insert(name.to_owned(), value).is_some() {
            return Err(format!("invalid or duplicate parameter {name}").into());
        }
    }
    Ok(out)
}
