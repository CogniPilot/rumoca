// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A launch-only proposal must win on a fresh, paired replay of the same
//! compiled functions. Keep these samples out of calibration and ranking.

use super::{
    Result,
    data::{Trial, fields},
    residency::baseline,
};
use std::{
    collections::BTreeMap,
    fs::{self, File},
    io::Write,
    path::Path,
};

pub(super) type Samples = BTreeMap<[u32; 2], BTreeMap<u32, u64>>;

pub(super) fn observations(raw: &str, full: [u32; 2]) -> Result<Samples> {
    let mut series = Samples::new();
    let mut allocations = BTreeMap::new();
    for row in raw.lines().skip(1) {
        let [a, b, x, y, round, ns] = fields(row)?;
        let shape = [a, b];
        if a == 0
            || b == 0
            || a > full[0]
            || b > full[1]
            || ns == 0
            || allocations
                .insert(shape, [x, y])
                .is_some_and(|prev| prev != [x, y])
            || series
                .entry(shape)
                .or_default()
                .insert(round, ns.into())
                .is_some()
        {
            return Err("invalid or repeated residency observation".into());
        }
    }
    let initial = allocations.get(&full).ok_or("missing control launch")?;
    let control = &series[&full];
    for (blocks, bytes) in allocations.iter() {
        if control.keys().ne(series[blocks].keys())
            || (0..2).any(|i| full[i].cmp(&blocks[i]) != bytes[i].cmp(&initial[i]))
        {
            return Err("unpaired timing or inconsistent reservation".into());
        }
    }
    Ok(series)
}

pub(super) const PAIRS: usize = 32;
pub(super) type Ratios = [f64; PAIRS];

fn contrast(series: &Samples, full: [u32; 2], expected: [u32; 2]) -> Result<Option<Ratios>> {
    let count = (2 * PAIRS) as u32;
    if series.len() > 2 || series[&full].keys().copied().ne(0..count) {
        return Err("expected two alternating runs in each timing pair".into());
    }
    if series.len() == 1 || !series.contains_key(&expected) || full == expected {
        // A ceiling attainable on the calibration binary may be unreachable
        // on a different kernel because allocations are quantized.
        return Ok(None);
    }
    let sum = |launch: &[u32; 2], i| {
        let elapsed = &series[launch];
        (elapsed[&i] + elapsed[&(i + 1)]) as f64
    };
    Ok(Some(std::array::from_fn(|i| {
        let start = 2 * i as u32;
        sum(&expected, start) / sum(&full, start)
    })))
}

pub(super) fn median(mut values: Ratios) -> f64 {
    values.sort_by(f64::total_cmp);
    0.5 * (values[PAIRS / 2 - 1] + values[PAIRS / 2])
}

#[derive(Default)]
struct Agreement {
    logs: Ratios,
    worst: f64,
    cases: usize,
}

impl Agreement {
    fn add(&mut self, ratios: Ratios) {
        for (total, value) in self.logs.iter_mut().zip(ratios) {
            *total += value.ln();
        }
        self.cases += 1;
        self.worst = self.worst.max(median(ratios));
    }

    fn assess(&self, required: usize) -> (usize, f64, f64, bool) {
        let wins = self.logs.iter().filter(|&&value| value < 0.).count();
        let complete = self.cases == required && required > 0;
        let ratio = median(self.logs.map(|x| (x / self.cases.max(1) as f64).exp()));
        // This is a conservative deployment rule. Repeats on one device do
        // not constitute independent hardware replicates.
        let accepted = complete && self.worst <= 1. && wins >= 23;
        let (ratio, worst) = if complete {
            (ratio, self.worst)
        } else {
            (f64::NAN, f64::NAN)
        };
        (wins, ratio, worst, accepted)
    }

    fn report(self, id: u32, required: usize, identical: usize) -> Result<()> {
        let (wins, ratio, worst, accepted) = self.assess(required);
        fs::write(
            "residency-verification.tsv",
            format!(
                "parent\tratio\tworst_ratio\taccepted\twins\tpairs\tchecked_cases\tidentical_launches\n{id}\t{ratio}\t{worst}\t{accepted}\t{wins}\t{PAIRS}\t{}\t{identical}\n",
                self.cases
            ),
        )?;
        println!(
            "Checked reservations against trial {id}, graph {ratio:.4}x, worst {worst:.4}x, {wins}/{PAIRS} wins, accepted {accepted}"
        );
        Ok(())
    }
}

pub(super) fn verify(input: &Path, trials: &[Trial]) -> Result<()> {
    let [id, a, b] = fields(&fs::read_to_string("residency-choice.tsv")?)?;
    let parent = trials.get(id as usize).ok_or("invalid residency parent")?;
    let source = input.join(format!("trial-{id:03}"));
    let root = input.join("reserved");
    let replay = Trial::load(&root)?;
    replay.check(parent)?;
    if replay.plan != parent.plan || replay.used != parent.used {
        return Err("changed deployment during launch comparison".into());
    }
    let full = baseline(parent);
    let mut identical = 0;
    let mut verified = Agreement::default();
    let mut out = File::create("residency-cases.tsv")?;
    writeln!(out, "case\tmedian_ratio\twins")?;
    for (name, case) in &parent.cases {
        // The capture reader checked a single block per world on each stage.
        let expected = std::array::from_fn(|i| match [a, b][i] {
            0 => full[i],
            cap if case.worlds <= cap => full[i],
            cap => cap,
        });
        let dir = root.join(name);
        for file in ["control.bin", "ticks.bin", "reservations.tsv"] {
            if fs::read(dir.join(file))? != fs::read(source.join(name).join(file))? {
                return Err("changed control or reservation during launch comparison".into());
            }
        }
        let rows = observations(&fs::read_to_string(dir.join("paired.tsv"))?, full)?;
        if expected == full && rows.len() == 1 {
            identical += 1;
            writeln!(out, "{name}\tidentical\t-")?;
        } else if let Some(ratios) = contrast(&rows, full, expected)? {
            let wins = ratios.iter().filter(|&&x| x < 1.).count();
            writeln!(out, "{name}\t{}\t{wins}", median(ratios))?;
            verified.add(ratios);
        }
    }
    verified.report(id, parent.cases.len() - identical, identical)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn incomplete_noisy_or_regressing_replays_retain_the_original() {
        let mut result = Agreement::default();
        assert!(!result.assess(0).3);
        result.add([0.9; PAIRS]);
        assert!(result.assess(1).3);
        assert!(!result.assess(2).3);
        result.add([1.01; PAIRS]);
        assert_eq!(result.assess(2).0, PAIRS);
        assert!(!result.assess(2).3);
        for n in 0..=PAIRS {
            let mut one = Agreement::default();
            one.add(std::array::from_fn(|i| if i < n { 0.9 } else { 1. }));
            assert_eq!(one.assess(1).3, n >= 23);
        }
    }

    #[test]
    fn matched_intervals_cancel_linear_drift_and_preserve_both_existing_limits() {
        let mut raw = String::from("header\n");
        for i in 0..64 {
            let d = if i % 2 == 0 { 1 } else { -1 };
            raw.push_str(&format!(
                "11 9 10 43 {i} {}\n9 7 53 91 {i} {}\n",
                100 - d,
                95 + d
            ));
        }
        let full = [11, 9];
        let rows = observations(&raw, full).unwrap();
        assert_eq!(contrast(&rows, full, [9, 7]).unwrap().unwrap(), [0.95; 32]);
        assert!(contrast(&rows, full, [10, 7]).unwrap().is_none());
        assert!(observations(&raw.replace("53 91", "53 43"), full).is_err());
        assert!(observations(&raw.replace("53 91", "9 91"), full).is_err());
        assert!(observations(&raw.replace("53 91 0", "53 91 64"), full).is_err());
    }
}
