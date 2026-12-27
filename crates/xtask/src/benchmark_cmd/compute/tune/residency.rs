// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A learned reservation is a proposal until the emitted deployment passes
//! the same exact trace checks and intact graph tests as the incumbent.

use super::{Request, Sample, read};
use crate::run_status;
use anyhow::{Context, Result, ensure};
use std::{fs, path::Path, process::Command};
use toml::{Table, Value};

fn bounds(line: &str, count: u32) -> Result<(u32, [u32; 2])> {
    let [parent, a, b]: [u32; 3] = line
        .split_whitespace()
        .map(str::parse)
        .collect::<Result<Vec<_>, _>>()?
        .try_into()
        .map_err(|_| anyhow::anyhow!("expected a parent and two occupancy ceilings"))?;
    ensure!(
        parent < count && a <= 32 && b <= 32,
        "invalid residency proposal"
    );
    Ok((parent, [a, b]))
}

fn tighter_limits(pair: &Table, mut proposed: [u32; 2]) -> Result<[u32; 2]> {
    if let Some(current) = pair.get("max_blocks_per_sm") {
        let caps = current
            .as_array()
            .context("expected two occupancy limits")?;
        ensure!(caps.len() == 2, "expected two occupancy limits");
        for (next, old) in proposed.iter_mut().zip(caps) {
            let limit = old
                .as_integer()
                .filter(|x| (0..=32).contains(x))
                .context("invalid occupancy limit")? as u32;
            if *next == 0 || (limit > 0 && limit < *next) {
                *next = limit;
            }
        }
    }
    Ok(proposed)
}

fn reserved(base: &Table, limits: [u32; 2]) -> Result<Table> {
    let mut candidate = base.clone();
    let pair = candidate
        .get_mut("cuda_maps")
        .and_then(|p| p.get_mut("pair"))
        .and_then(Value::as_table_mut)
        .context("missing launch pair")?;
    let limits = tighter_limits(pair, limits)?;
    pair.insert(
        "max_blocks_per_sm".into(),
        Value::Array(limits.map(Value::from).to_vec()),
    );
    ensure!(
        read(&candidate)? == read(base)?,
        "reservation changed the algorithm"
    );
    Ok(candidate)
}

impl Request<'_> {
    pub(super) fn check_residency(
        &self,
        base: Table,
        mut measure: impl FnMut(&Path, Sample<'_>) -> Result<()>,
    ) -> Result<Table> {
        let choice = self.output.join("residency-choice.tsv");
        if !choice.try_exists()? {
            return Ok(base);
        }
        let (parent, limits) = bounds(&fs::read_to_string(choice)?, self.count)?;
        if limits == [0; 2] {
            println!("Predicted best residency is the original launch");
            return Ok(base);
        }
        let dir = self.output.join("reserved");
        let source = self.output.join(format!("trial-{parent:03}"));
        let issued = fs::read_to_string(source.join("deployment.toml"))?.parse::<Table>()?;
        ensure!(
            issued == base,
            "occupancy parent differs from the measured choice"
        );
        let candidate = reserved(&base, limits)?;
        fs::create_dir(&dir)?;
        fs::copy(source.join("knobs.tsv"), dir.join("knobs.tsv"))?;
        let config = dir.join("deployment.toml");
        fs::write(&config, toml::to_string(&candidate)?)?;
        println!("Checking occupancy limits {limits:?} against trial {parent}");
        measure(
            &dir,
            Sample::Replay {
                build: &source.join("build"),
                limits,
            },
        )?;
        let mut cmd = Command::new(self.output.canonicalize()?.join("estimator"));
        cmd.current_dir(self.output)
            .arg(self.count.to_string())
            .arg(self.count.to_string())
            .arg(self.output.canonicalize()?)
            .arg("--verify-residency");
        run_status(cmd)?;
        let data = fs::read_to_string(self.output.join("residency-verification.tsv"))?;
        match data.lines().nth(1).and_then(|line| line.split('\t').nth(3)) {
            Some("true") => Ok(candidate),
            Some("false") => Ok(base),
            _ => anyhow::bail!("missing verified occupancy decision"),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn proposal_must_reference_a_checked_parent_and_two_caps() {
        assert_eq!(bounds("2 11 0", 3).unwrap(), (2, [11, 0]));
        for malformed in ["3 11 0", "1 11", "0 0 33", "0 0 1 2", "1 0 -1"] {
            assert!(bounds(malformed, 3).is_err());
        }
    }

    #[test]
    fn existing_limits_cannot_be_relaxed_on_either_stage() {
        let pair: Table = "max_blocks_per_sm = [9, 10]".parse().unwrap();
        assert_eq!(tighter_limits(&pair, [0, 0]).unwrap(), [9, 10]);
        assert_eq!(tighter_limits(&pair, [8, 11]).unwrap(), [8, 10]);
        assert!(tighter_limits(&"max_blocks_per_sm=[1]".parse().unwrap(), [0, 0]).is_err());
    }

    #[test]
    fn runtime_limits_preserve_register_budget_and_order() {
        let base: Table = r#"
            [cuda_maps.pair]
            threads=[32,32]
            workers_per_world=[32,32]
            min_blocks_per_sm=[12,12]
            pivot_band=8
            pivot_unroll=1
            triangle_rows=3
            [cuda_maps.pair.order]
            buckets=64
            width=2
        "#
        .parse()
        .unwrap();
        let result = reserved(&base, [9, 0]).unwrap();
        assert_eq!(
            result["cuda_maps"]["pair"]["max_blocks_per_sm"][0].as_integer(),
            Some(9)
        );
        assert_eq!(read(&base).unwrap(), read(&result).unwrap());
    }
}
