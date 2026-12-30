// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compare the two independently integrated SONIC 089 trajectories. Read
//! one field at one tick at a time, even for multi-gigabyte recordings.

use super::{Pair, Report, agibot::mode, word};
use anyhow::{Context, Result, ensure};
use std::{fs::File, io::Read, path::Path};

const TICKS: usize = 24 * 4;
const STATE: [(&str, usize); 4] = [
    ("qpos", 68),
    ("qvel", 61),
    ("qacc_warmstart", 61),
    ("time", 1),
];
const STAGES: [(&str, usize); 10] = [
    ("ctrl", 31),
    ("xpos", 47 * 3),
    ("xquat", 47 * 4),
    ("M", 654),
    ("qfrc_smooth", 61),
    ("qacc_smooth", 61),
    ("qfrc_constraint", 61),
    ("solver_niter", 1),
    ("nefc", 1),
    ("overflow", 1),
];

fn open(root: &Path, name: &str, size: usize) -> Result<File> {
    let path = root.join(format!("{name}.bin"));
    let file = File::open(&path).with_context(|| path.display().to_string())?;
    ensure!(
        file.metadata()?.len() == size as u64,
        "wrong length for {}",
        path.display()
    );
    Ok(file)
}

fn pairs(name: &str, a: &[u8], b: &[u8], values: &mut Vec<(f64, f64)>) -> Result<()> {
    let words = a.as_chunks::<4>().0.iter().zip(b.as_chunks::<4>().0);
    values.clear();
    if matches!(name, "nefc" | "solver_niter" | "overflow") {
        for (&x, &y) in words {
            let (x, y) = (u32::from_le_bytes(x), u32::from_le_bytes(y));
            // The pinned flat preset permits only Newton and line-search limit flags.
            let valid = match name {
                "solver_niter" => x.max(y) <= 10,
                "nefc" => x.max(y) <= 300,
                _ => (x | y) & !((1 << 9) | (1 << 10)) == 0,
            };
            ensure!(valid, "invalid SONIC {name} counters {x}, {y}");
            values.push((x.into(), y.into()));
        }
    } else {
        values.extend(
            words.map(|(&x, &y)| (f32::from_le_bytes(x) as f64, f32::from_le_bytes(y) as f64)),
        );
    }
    Ok(())
}

fn field(
    pair: Pair<'_>,
    report: &mut Report,
    worlds: usize,
    update: usize,
    (name, width): (&str, usize),
    state: bool,
) -> Result<()> {
    let frames = TICKS + usize::from(state);
    let stride = worlds * width * 4;
    let mut first = open(pair.first, name, frames * stride)?;
    let mut second = open(pair.second, name, frames * stride)?;
    let mut a = vec![0; stride];
    let mut b = vec![0; stride];
    let mut values = Vec::with_capacity(worlds * width);
    let label = format!("physics/{name}");
    for frame in 0..frames {
        first.read_exact(&mut a)?;
        second.read_exact(&mut b)?;
        if update == 1 && frame == 0 && (state || name == "ctrl") {
            ensure!(a == b, "different initial {name} before physics");
        }
        let tick = match frame.checked_sub(usize::from(state)) {
            Some(tick) => tick.to_string(),
            None => "start".to_string(),
        };
        pairs(name, &a, &b, &mut values)?;
        report
            .row(update, &label, &tick, &values)
            .with_context(|| format!("checking {label} at update {update}, tick {tick}"))?;
        if name == "solver_niter" {
            let max = values
                .iter()
                .fold((0.0_f64, 0.0_f64), |(x, y), &(i, j)| (x.max(i), y.max(j)));
            report.row(update, "physics/max_niter", &tick, &[max])?;
        }
    }
    Ok(())
}

pub(super) fn collect(pair: Pair<'_>, report: &mut Report) -> Result<()> {
    // agibot::collect already checked common inputs, counts and pre-physics actions.
    let worlds = word(pair.first, "worlds")?;
    let updates = word(pair.first, "updates")?;
    for update in 1..=updates {
        let path = format!("update-{update:03}/physics");
        let first = pair.first.join(&path);
        let second = pair.second.join(&path);
        for (dir, parent) in [(&first, pair.first), (&second, pair.second)] {
            ensure!(
                mode(dir)? == mode(parent)?,
                "inconsistent reduction mode for {}",
                dir.display()
            );
        }
        let frames = Pair {
            first: &first,
            second: &second,
        };
        for key in STATE {
            field(frames, report, worlds, update, key, true)?;
        }
        for key in STAGES {
            field(frames, report, worlds, update, key, false)?;
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;

    #[test]
    fn counters_are_integers_and_capacity_faults_are_fatal() -> Result<()> {
        let mut values = Vec::new();
        let check = |x: u32| x.to_le_bytes();
        pairs("solver_niter", &check(9), &check(10), &mut values)?;
        assert_eq!(values, [(9.0, 10.0)]);
        pairs("overflow", &check(512), &check(1536), &mut values)?;
        assert_eq!(values, [(512.0, 1536.0)]);
        for (name, bad) in [("solver_niter", 11), ("overflow", 1), ("nefc", 301)] {
            assert!(pairs(name, &check(bad), &check(0), &mut values).is_err());
        }
        Ok(())
    }

    #[test]
    fn initial_state_is_separate_from_post_tick_states() -> Result<()> {
        let a = tempfile::tempdir()?;
        let b = tempfile::tempdir()?;
        let pair = Pair {
            first: a.path(),
            second: b.path(),
        };
        let mut report = Report {
            header: String::new(),
            output: String::new(),
            by_step: false,
        };
        let mut frames = vec![0; (TICKS + 1) * 4];
        fs::write(pair.first.join("time.bin"), &frames)?;
        let path = pair.second.join("time.bin");
        let mut record = |bytes: &[u8]| -> Result<()> {
            fs::write(&path, bytes)?;
            field(pair, &mut report, 1, 1, ("time", 1), true)
        };
        assert!(record(&frames[4..]).is_err());
        frames[0] = 1;
        assert!(record(&frames).is_err());
        frames[0] = 0;
        frames[4..8].copy_from_slice(&f32::NAN.to_le_bytes());
        assert!(record(&frames).is_err());
        frames[4..8].copy_from_slice(&1.0_f32.to_le_bytes());
        record(&frames)?;
        assert!(report.output.contains("physics/time\t0\t1\t1\t"));
        Ok(())
    }
}
