// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Check the binary identity and alternating order of paired graph timings.
//! Earlier captures contain only independent whole-graph observations.

use super::{
    Result,
    data::{fields, median},
    paired,
};
use std::{collections::BTreeMap, fs, path::Path};

type Digest = [u8; 64];

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct Images {
    trial: Digest,
    control: Option<Digest>,
}

fn digest(text: &str) -> Result<Digest> {
    if !text.as_bytes().iter().all(|c| c.is_ascii_hexdigit()) {
        return Err("invalid CUDA image identifier".into());
    }
    Ok(text.as_bytes().try_into()?)
}

impl Images {
    fn parse(row: &str) -> Result<Self> {
        let (trial, control) = row
            .trim_end()
            .split_once('\t')
            .ok_or("missing control image field")?;
        Ok(Self {
            trial: digest(trial)?,
            control: (control != "-").then(|| digest(control)).transpose()?,
        })
    }

    pub fn read(dir: &Path) -> Result<Option<Self>> {
        let path = dir.join("images.tsv");
        if !path.try_exists()? {
            return Ok(None);
        }
        Ok(Some(Self::parse(&fs::read_to_string(path)?)?))
    }

    pub fn paired(self) -> bool {
        self.control.is_some()
    }

    pub fn check(self, base: Option<Self>) -> Result<()> {
        if self.paired() && self.control != base.map(|b| b.trial) {
            return Err("control binary is not the original deployment".into());
        }
        Ok(())
    }
}

fn graph_rounds(table: &str) -> Result<Vec<u64>> {
    let mut replay = BTreeMap::new();
    for row in table.lines().skip(1) {
        let [round, time] = fields(row)?;
        if replay.insert(round, u64::from(time)).is_some() {
            return Err("duplicate graph round".into());
        }
    }
    if replay.keys().copied().ne(1..=replay.len() as u32) {
        return Err("missing graph round".into());
    }
    Ok(replay.into_values().collect())
}

// Sum both orders before taking a ratio so a constant first-launch cost
// enters the numerator and denominator once each.
fn compare(proposed: &[u64], control: &str) -> Result<f64> {
    if proposed.len() != paired::PAIRS * 2 || proposed.contains(&0) {
        return Err("incomplete graph comparison".into());
    }
    let mut baseline = Vec::new();
    for row in control.lines().skip(1) {
        let [round, first, ns] = fields(row)?;
        if round as usize != baseline.len() + 1 || first != round % 2 || ns == 0 {
            return Err("expected alternating control and candidate timings".into());
        }
        baseline.push(u64::from(ns));
    }
    if baseline.len() != proposed.len() {
        return Err("graph timing has no matching control".into());
    }
    let ratios = std::array::from_fn(|i| {
        let sum = |v: &[u64]| v[2 * i] as f64 + v[2 * i + 1] as f64;
        sum(proposed) / sum(&baseline)
    });
    Ok(paired::median(ratios))
}

pub fn measure(dir: &Path, paired: bool) -> Result<(f64, Option<f64>)> {
    let rounds = graph_rounds(&fs::read_to_string(dir.join("graph.tsv"))?)?;
    let table = dir.join("graph-control.tsv");
    if paired != table.try_exists()? {
        return Err("control timing and image record disagree".into());
    }
    let ratio = paired
        .then(|| compare(&rounds, &fs::read_to_string(table)?))
        .transpose()?;
    Ok((median(rounds)?, ratio))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fmt::Write;

    #[test]
    fn graph_replays_cannot_duplicate_or_skip_rounds() {
        let sample = "round\tns\n1\t10\n3\t30\n2\t20\n";
        assert_eq!(median(graph_rounds(sample).unwrap()).unwrap(), 20.);
        assert!(graph_rounds(&format!("{sample}3\t15\n")).is_err());
        assert!(graph_rounds(&format!("{sample}5\t15\n")).is_err());
    }

    #[test]
    fn controls_are_bound_to_the_exact_reference_deployment() {
        let a = "a".repeat(64);
        let b = "b".repeat(64);
        let baseline = Images::parse(&format!("{a}\t-")).unwrap();
        let proposal = Images::parse(&format!("{b}\t{a}")).unwrap();
        proposal.check(Some(baseline)).unwrap();
        assert!(proposal.check(None).is_err());
        assert!(proposal.check(Some(proposal)).is_err());
        assert!(Images::parse(&format!("{a}\tshort")).is_err());
        assert!(Images::parse(&format!("{a}\t{b}\n{a}\t-")).is_err());
    }

    #[test]
    fn timing_pairs_reject_missing_or_misordered_samples_and_resist_clock_drift() {
        let mut text = String::from("round\tcontrol_first\tns\n");
        let mut proposed = Vec::new();
        for i in 1..=paired::PAIRS * 2 {
            let factor = i.div_ceil(2);
            let first = i % 2;
            writeln!(text, "{i}\t{first}\t{}", factor * (10 + first)).unwrap();
            proposed.push((factor * (9 - first)) as u64);
        }
        assert_eq!(compare(&proposed, &text).unwrap(), 17. / 21.);
        assert!(compare(&proposed, &text.replacen("1\t1\t11", "1\t0\t11", 1)).is_err());
        assert!(compare(&proposed, &text.replacen("2\t0\t10", "2\t0\t0", 1)).is_err());
        assert!(compare(&proposed, &text.replacen("2\t0\t10", "1\t1\t11", 1)).is_err());
        assert!(compare(&proposed, text.trim_end().rsplit_once('\n').unwrap().0).is_err());
        assert!(compare(&proposed[..62], &text).is_err());
    }
}
