// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
//! Per-core and shared last-level cache curves. Never use an observation
//! from a held-out footprint or from the acquisition being replayed as a knot.

use super::{
    Result, cache_curve,
    cases::Split,
    data::{CACHE, Cell, Data, median},
};
use std::{
    collections::BTreeMap,
    fs::File,
    io::{BufWriter, Write},
};

type Points = BTreeMap<usize, f64>;

pub(crate) struct Curves(BTreeMap<Cell, Points>);

fn key(cell: &Cell) -> Cell {
    let mut key = cell.clone();
    key.bytes = 0;
    key
}

impl Curves {
    pub fn train(data: &Data) -> Self {
        let mut curves = BTreeMap::<Cell, Points>::new();
        for s in &data.rows {
            if CACHE.contains(&s.cell.kind.as_str()) && s.cell.split() == Split::Train {
                curves
                    .entry(key(&s.cell))
                    .or_default()
                    .insert(s.cell.bytes, s.ns);
            }
        }
        Self(curves)
    }

    pub fn estimate(&self, cell: &Cell) -> Result<f64> {
        let points = self.0.get(&key(cell)).ok_or("unmeasured cache group")?;
        let n = cell.bytes;
        let (&a, &lo) = points
            .range(..=n)
            .next_back()
            .or_else(|| points.first_key_value())
            .ok_or("empty cache curve")?;
        let (&b, &hi) = points
            .range(n..)
            .next()
            .or_else(|| points.last_key_value())
            .ok_or("empty cache curve")?;
        let (ns,) = cache_curve::apply(n as f64, a as f64, b as f64, lo, hi)
            .map_err(|_| "cache interpolation failed")?;
        if !ns.is_finite() || ns <= 0. {
            return Err("invalid cache estimate".into());
        }
        Ok(ns)
    }

    fn save(&self) -> Result<()> {
        let mut file = BufWriter::new(File::create_new("cache-curves.tsv")?);
        writeln!(file, "kind\tcpu\tworkers\tbytes\tns_per_access")?;
        for (key, curve) in &self.0 {
            for (bytes, time) in curve {
                writeln!(
                    file,
                    "{}\t{}\t{}\t{bytes}\t{time}",
                    key.kind,
                    key.cpu,
                    key.mask()
                )?;
            }
        }
        file.flush()?;
        Ok(())
    }
}

#[derive(Default)]
struct Team {
    estimate: f64,
    rounds: Vec<f64>,
}

impl Team {
    fn add(&mut self, estimate: f64, measurements: &[f64]) {
        self.estimate = self.estimate.max(estimate);
        self.rounds.resize(measurements.len(), 0.);
        for (t, &v) in self.rounds.iter_mut().zip(measurements) {
            *t = t.max(v);
        }
    }
}

type Choices = BTreeMap<(String, usize, usize), BTreeMap<String, Team>>;

fn decisions(placements: Choices, index: usize) -> Result<()> {
    let mut file = BufWriter::new(File::create_new(format!("affinity-{index}.tsv"))?);
    writeln!(
        file,
        "kind\tbytes_per_worker\tworkers\toptions\tchosen\tbest\tpredicted_ns\tchosen_ns\tbest_ns\tregret_pct"
    )?;
    for ((kind, bytes, workers), options) in placements {
        if options.len() < 2 {
            continue;
        }
        let groups = options
            .into_iter()
            .map(|(id, team)| (id, team.estimate, median(team.rounds)))
            .collect::<Vec<_>>();
        let chosen = groups
            .iter()
            .min_by(|a, b| a.1.total_cmp(&b.1))
            .ok_or("missing prediction")?;
        let best = groups
            .iter()
            .min_by(|a, b| a.2.total_cmp(&b.2))
            .ok_or("missing timing")?;
        writeln!(
            file,
            "{kind}\t{bytes}\t{workers}\t{}\t{}\t{}\t{}\t{}\t{}\t{:.4}",
            groups.len(),
            chosen.0,
            best.0,
            chosen.1,
            chosen.2,
            best.2,
            100. * (chosen.2 / best.2 - 1.)
        )?;
    }
    file.flush()?;
    Ok(())
}

pub(super) fn report(training: &Data, score: &Data, index: usize, test: bool) -> Result<()> {
    let curves = Curves::train(training);
    if index == 0 {
        curves.save()?;
    }
    let mut results = BufWriter::new(File::create_new(format!("cache-errors-{index}.tsv"))?);
    writeln!(
        results,
        "kind\tsplit\tcpu\tworkers\tbytes\tpredicted_ns\tactual_ns\tape_pct"
    )?;
    let mut groups = Choices::new();
    for s in &score.rows {
        let c = &s.cell;
        let split = c.split();
        if !CACHE.contains(&c.kind.as_str())
            || split == Split::Train
            || (!test && split == Split::Test)
        {
            continue;
        }
        let estimate = curves.estimate(c)?;
        writeln!(
            results,
            "{}\t{split:?}\t{}\t{}\t{}\t{estimate}\t{}\t{:.5}",
            c.kind,
            c.cpu,
            c.mask(),
            c.bytes,
            s.ns,
            (estimate / s.ns - 1.).abs() * 100.
        )?;
        let choices = groups
            .entry((c.kind.clone(), c.bytes, c.workers.len()))
            .or_default();
        choices
            .entry(c.mask())
            .or_default()
            .add(estimate, &s.repeats);
    }
    results.flush()?;
    decisions(groups, index)
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn cache_curve_interpolates_log_cost_and_clamps_outside_knots() {
        let mut cell = Cell::new("chase", 0, 2048, 0);
        let model = Curves(BTreeMap::from([(
            key(&cell),
            BTreeMap::from([(1024, 2.), (4096, 8.)]),
        )]));
        assert!((model.estimate(&cell).unwrap() - 4.).abs() < 1e-12);
        cell.bytes = 8192;
        assert_eq!(model.estimate(&cell).unwrap(), 8.);
        cell.workers.push(1);
        assert!(model.estimate(&cell).is_err());
    }

    #[test]
    fn team_uses_slowest_worker_per_round() {
        let mut team = Team::default();
        team.add(2., &[1., 9., 1.]);
        team.add(3., &[1., 1., 6.]);
        assert_eq!(team.estimate, 3.);
        assert_eq!(median(team.rounds), 6.);
    }
}
