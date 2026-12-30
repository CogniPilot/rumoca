// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Disclose first-update overhead separately without changing the primary clock.

use super::Sample;
use anyhow::{Context as _, Result, ensure};
use serde::Deserialize;
use std::{
    fs::File,
    io::{BufRead, BufReader},
    path::Path,
};

#[derive(Deserialize)]
struct First {
    update: u32,
    wall_s: f64,
    env_steps: u64,
}

impl Sample {
    pub(super) fn upstream_clock(self, path: &Path, updates: u32) -> Result<Self> {
        let mut row = String::new();
        BufReader::new(File::open(path.join("log.jsonl"))?).read_line(&mut row)?;
        let first: First = serde_json::from_str(&row).context("missing first training update")?;
        ensure!(
            first.update == 0
                && first.env_steps.checked_mul(u64::from(updates)) == Some(self.transitions),
            "first log record must contain one complete learner window"
        );
        self.first_clock(first.wall_s, updates)
    }

    pub(super) fn first_clock(mut self, first: f64, updates: u32) -> Result<Self> {
        let count = u64::from(updates);
        ensure!(
            count > 1
                && self.transitions.is_multiple_of(count)
                && first > 0.
                && first < self.seconds,
            "invalid first-update clock"
        );
        let after = (self.transitions - self.transitions / count) as f64 / (self.seconds - first);
        ensure!(after.is_finite() && after > 0., "invalid post-start rate");
        self.quality.insert("first_update_wall_s".into(), first);
        self.quality.insert("post_first_steps_s".into(), after);
        Ok(self)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::benchmark_cmd::robot_study::Engine;
    use std::fs;

    fn sample() -> Sample {
        Sample {
            engine: Engine::Nabla,
            seed: 0,
            block: "full".into(),
            transitions: 192,
            seconds: 10.,
            evidence: "log.jsonl".into(),
            quality: Default::default(),
            curve: Default::default(),
        }
    }

    #[test]
    fn startup_is_visible_but_full_clock_is_preserved() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let file = dir.path().join("log.jsonl");
        fs::write(&file, "{\"update\":0,\"wall_s\":8,\"env_steps\":64}\n{}\n")?;
        let s = sample().upstream_clock(dir.path(), 3)?;
        assert_eq!(s.seconds, 10.);
        assert_eq!(s.quality["post_first_steps_s"], 64.);
        for value in [0., 10., 11., f64::NAN] {
            assert!(sample().first_clock(value, 3).is_err());
        }
        fs::write(&file, "{\"update\":1,\"wall_s\":8,\"env_steps\":128}\n")?;
        assert!(sample().upstream_clock(dir.path(), 3).is_err());
        Ok(())
    }
}
