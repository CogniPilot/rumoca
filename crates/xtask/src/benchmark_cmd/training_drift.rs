// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Paired, untimed comparisons of complete live updates. A second run
//! of the same engine can be used to measure its own run-to-run spread.

mod agibot;
mod microduck;
mod physics;
pub(super) mod replays;

pub(super) use agibot::record_initial_policy;
pub(super) use microduck::INPUT_FIELDS as MICRODUCK_INPUTS;

use anyhow::{Context, Result, ensure};
use std::{
    fmt::Write,
    fs,
    path::{Path, PathBuf},
};

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct Args {
    /// First live sampling capture, e.g. the default Warp reference.
    first: PathBuf,
    /// Second live sampling capture from the same seed and model.
    second: PathBuf,
    /// Also report each decision and the final bootstrap observation.
    #[arg(long)]
    by_step: bool,
    /// Compare recorded AgiBot states, forces and solver diagnostics at every physics tick.
    #[arg(long, conflicts_with = "microduck")]
    by_tick: bool,
    /// Use the six-decision BAM walking capture from microduck-cuda --walking-record-live.
    #[arg(long)]
    microduck: bool,
}

fn data(dir: &Path, name: &str, bytes: usize) -> Result<Vec<u8>> {
    let path = dir.join(format!("{name}.bin"));
    let contents = fs::read(&path).with_context(|| path.display().to_string())?;
    ensure!(
        contents.len() == bytes,
        "wrong size for {}: expected {bytes}, found {}",
        path.display(),
        contents.len()
    );
    Ok(contents)
}

fn word(dir: &Path, name: &str) -> Result<usize> {
    let value = data(dir, name, 4)?
        .try_into()
        .map_err(|_| anyhow::anyhow!("invalid {name}"))?;
    Ok(u32::from_le_bytes(value) as usize)
}

#[derive(Clone, Copy)]
struct Pair<'a> {
    first: &'a Path,
    second: &'a Path,
}

impl Pair<'_> {
    fn identical(&self, name: &str, bytes: usize) -> Result<()> {
        ensure!(
            data(self.first, name, bytes)? == data(self.second, name, bytes)?,
            "different input {name}"
        );
        Ok(())
    }

    fn floats(&self, name: &str, count: usize, double: bool) -> Result<Vec<(f64, f64)>> {
        let bytes = count * if double { 8 } else { 4 };
        let a = data(self.first, name, bytes)?;
        let b = data(self.second, name, bytes)?;
        let pairs: Vec<_> = if double {
            a.as_chunks::<8>()
                .0
                .iter()
                .zip(b.as_chunks::<8>().0)
                .map(|(&x, &y)| (f64::from_le_bytes(x), f64::from_le_bytes(y)))
                .collect()
        } else {
            a.as_chunks::<4>()
                .0
                .iter()
                .zip(b.as_chunks::<4>().0)
                .map(|(&x, &y)| {
                    (
                        f64::from(f32::from_le_bytes(x)),
                        f64::from(f32::from_le_bytes(y)),
                    )
                })
                .collect()
        };
        ensure!(
            pairs.iter().all(|(x, y)| x.is_finite() && y.is_finite()),
            "nonfinite value in {name}"
        );
        Ok(pairs)
    }
}

#[derive(Debug)]
struct Summary {
    count: usize,
    changed: usize,
    first: f64,
    second: f64,
    rms: f64,
    p99: f64,
    peak: f64,
    peak_index: usize,
}

fn summary(values: &[(f64, f64)]) -> Result<Summary> {
    ensure!(!values.is_empty(), "no paired values");
    let count = values.len();
    let mut first = 0.;
    let mut second = 0.;
    let mut changed = 0;
    let mut squared = 0.;
    let mut errors = Vec::with_capacity(count);
    let mut peak = 0.;
    let mut peak_index = 0;
    for (i, &(x, y)) in values.iter().enumerate() {
        first += x;
        second += y;
        changed += usize::from(x.to_bits() != y.to_bits());
        let error = (y - x).abs();
        if error > peak {
            peak = error;
            peak_index = i;
        }
        squared += error * error;
        errors.push(error);
    }
    ensure!(
        squared.is_finite() && first.is_finite() && second.is_finite(),
        "invalid paired sums"
    );
    let p99 = *errors
        .select_nth_unstable_by((count * 99).div_ceil(100) - 1, f64::total_cmp)
        .1;
    Ok(Summary {
        count,
        changed,
        first: first / count as f64,
        second: second / count as f64,
        rms: (squared / count as f64).sqrt(),
        p99,
        peak,
        peak_index,
    })
}

struct Report {
    header: String,
    output: String,
    by_step: bool,
}

impl Report {
    fn row(&mut self, update: usize, field: &str, step: &str, values: &[(f64, f64)]) -> Result<()> {
        let Summary {
            count,
            changed,
            first,
            second,
            rms,
            p99,
            peak,
            peak_index,
        } = summary(values)?;
        writeln!(
            self.output,
            "{}\t{update}\t{field}\t{step}\t{count}\t{changed}\t{first:.10e}\t{second:.10e}\t{rms:.10e}\t{p99:.10e}\t{peak:.10e}\t{peak_index}",
            self.header
        )?;
        Ok(())
    }

    fn sequence(
        &mut self,
        update: usize,
        field: &str,
        frames: usize,
        values: &[(f64, f64)],
    ) -> Result<()> {
        ensure!(
            frames > 0 && values.len().is_multiple_of(frames),
            "uneven time series"
        );
        self.row(update, field, "all", values)?;
        if self.by_step {
            for (i, frame) in values.chunks_exact(values.len() / frames).enumerate() {
                self.row(update, field, &i.to_string(), frame)?;
            }
        }
        Ok(())
    }
}

const HEADER: &str = "worlds\tfirst_mode\tsecond_mode\tupdate\tfield\tstep\tcount\tchanged\tfirst_mean\tsecond_mean\trms_delta\tp99_abs_delta\tmax_abs_delta\tmax_abs_index\n";

fn collect(args: &Args) -> Result<String> {
    let pair = Pair {
        first: &args.first,
        second: &args.second,
    };
    let mut report = Report {
        header: String::new(),
        output: String::new(),
        by_step: args.by_step,
    };
    if args.microduck {
        microduck::collect(pair, &mut report)?;
    } else {
        agibot::collect(pair, &mut report)?;
        if args.by_tick {
            physics::collect(pair, &mut report)?;
        }
    }
    Ok(report.output)
}

pub(crate) fn run(args: &Args) -> Result<()> {
    print!("{HEADER}{}", collect(args)?);
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn paired_errors_count_signed_zeros_and_keep_outliers() -> Result<()> {
        let mut pairs = vec![(1., 1.); 100];
        pairs[0] = (-0., 0.);
        pairs[1] = (0., 2.);
        pairs[2] = (4., -1.);
        let s = summary(&pairs)?;
        assert_eq!((s.count, s.changed, s.p99, s.peak), (100, 3, 2., 5.));
        assert_eq!(s.rms, 0.29_f64.sqrt());
        assert_eq!(s.peak_index, 2);
        assert_eq!(summary(&[(1., -1.)])?.p99, 2.);
        assert!(summary(&[]).is_err());
        assert!(summary(&[(0., f64::NAN)]).is_err());
        Ok(())
    }

    #[test]
    fn equal_byte_counts_are_insufficient_for_common_inputs() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let other = tempfile::tempdir()?;
        let pair = Pair {
            first: dir.path(),
            second: other.path(),
        };
        fs::write(dir.path().join("noise.bin"), 0_f32.to_le_bytes())?;
        fs::write(other.path().join("noise.bin"), 1_f32.to_le_bytes())?;
        assert!(pair.identical("noise", 4).is_err());
        assert_eq!(pair.floats("noise", 1, false)?, vec![(0., 1.)]);
        assert!(pair.floats("noise", 2, false).is_err());
        Ok(())
    }
}
