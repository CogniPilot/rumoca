// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Paired CPU timings of the Modelica guard localization and fixed contact schedules.

use super::training_samples::median;
use anyhow::{Context, Result, ensure};
use std::{
    fs::{self, File},
    io::Write,
    path::{Path, PathBuf},
    process::Command,
};

#[derive(clap::Args, Debug, Clone, Eq, PartialEq)]
pub(crate) struct Args {
    /// Fresh directory for generated code and raw measurements.
    output: PathBuf,
    /// OpenModelica compiler.
    #[arg(long, default_value = "omc")]
    omc: PathBuf,
    /// Samples per case. Rotate the starting method each round.
    #[arg(long, default_value_t = 7, value_parser = clap::value_parser!(u32).range(1..))]
    rounds: u32,
    /// Repetitions of the same 101 initial conditions in each timed batch.
    #[arg(long, default_value_t = 100, value_parser = clap::value_parser!(u32).range(1..=100_000))]
    cycles: u32,
}

const POINTS: u32 = 101;

#[derive(Clone, Copy)]
enum Starts {
    Original(u32),
    PhaseSweep,
    ReleaseBoundary,
}

impl Starts {
    fn count(self) -> u32 {
        match self {
            Self::Original(count) => count,
            Self::PhaseSweep => 3 * 256,
            Self::ReleaseBoundary => 1,
        }
    }
}

fn capture(command: &mut Command) -> Result<String> {
    let output = command
        .output()
        .with_context(|| format!("run {command:?}"))?;
    ensure!(
        output.status.success(),
        "{command:?} failed\n{}\n{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    Ok(String::from_utf8(output.stdout)?)
}

#[derive(Debug)]
struct Batch {
    seconds: f64,
    means: [f64; 6],
}

impl Batch {
    fn parse(log: &str) -> Result<Self> {
        let line = log
            .lines()
            .find(|s| s.trim_end().ends_with("] initialization"))
            .context("missing OpenModelica initialization timer")?;
        let seconds: f64 = line
            .split_whitespace()
            .find_map(|s| s.strip_suffix('s')?.parse().ok())
            .context("invalid initialization timer")?;
        ensure!(
            seconds > 0.0 && seconds.is_finite(),
            "invalid duration {seconds}"
        );
        let row = log
            .lines()
            .find(|s| s.starts_with("time="))
            .context("missing means")?;
        let mut means = [0.0_f64; 6];
        for (i, value) in means.iter_mut().enumerate() {
            let key = format!("means[{}]=", i + 1);
            *value = row
                .split(',')
                .find_map(|s| s.strip_prefix(&key))
                .with_context(|| format!("missing {key}"))?
                .parse()?;
            ensure!(value.is_finite(), "nonfinite result {key}{value}");
        }
        Ok(Self { seconds, means })
    }
}

#[derive(Clone, Copy)]
enum Schedule {
    Events,
    Fixed(u32),
}

impl Schedule {
    const BASIC: [Self; 2] = [Self::Events, Self::Fixed(4)];
    const REFINEMENT: [Self; 7] = [
        Self::Events,
        Self::Fixed(4),
        Self::Fixed(20),
        Self::Fixed(80),
        Self::Fixed(200),
        Self::Fixed(220),
        Self::Fixed(400),
    ];

    fn label(self) -> String {
        match self {
            Self::Events => "events".to_owned(),
            Self::Fixed(ticks) => format!("fixed-{ticks}"),
        }
    }
}

#[derive(Clone, Copy)]
enum Query {
    Timing,
    Mean,
    Worst,
    SpeedSlope,
}

struct Accuracy {
    mean: [f64; 6],
    worst: [f64; 6],
    speed_slope: Option<f64>,
}

fn write_values(out: &mut File, values: &[f64]) -> Result<()> {
    for value in values {
        write!(out, "\t{value}")?;
    }
    Ok(())
}

impl Accuracy {
    fn state_and_times(&self) -> bool {
        let [gap, speed, on, off, _, _] = self.worst;
        gap <= 1e-4 && speed <= 0.01 && on <= 1e-4 && off <= 1e-4
    }

    fn report(&self, out: &mut File) -> Result<()> {
        write_values(out, &self.mean)?;
        write_values(out, &self.worst)?;
        let slope = self.speed_slope.map_or_else(String::new, |v| v.to_string());
        write!(out, "\t{slope}\t{}", self.state_and_times())?;
        Ok(())
    }
}

struct Case<'a> {
    dir: &'a Path,
    contact: bool,
    reverse: bool,
}

impl Case<'_> {
    fn batch(&self, schedule: Schedule, starts: Starts, query: Query) -> Result<Batch> {
        let (localized, ticks) = match schedule {
            Schedule::Events => (true, 4),
            Schedule::Fixed(ticks) => (false, ticks),
        };
        let validate = !matches!(query, Query::Timing);
        let maximum = matches!(query, Query::Worst | Query::SpeedSlope);
        let speed = matches!(query, Query::SpeedSlope);
        let count = starts.count();
        let phase = matches!(starts, Starts::PhaseSweep);
        let boundary = matches!(starts, Starts::ReleaseBoundary);
        let switches = format!(
            "-override=count={count},contact={},localized={localized},reverse={},ticks={ticks},\
             validate={validate},maximum={maximum},speedOnly={speed},\
             phaseSweep={phase},boundary={boundary}",
            self.contact, self.reverse
        );
        let log = capture(
            Command::new(self.dir.join("ContactTiming"))
                .current_dir(self.dir)
                .env("OPENBLAS_NUM_THREADS", "1")
                .env("OMP_NUM_THREADS", "1")
                .env("GC_NPROCS", "1")
                .args([
                    "-noemit",
                    "-lv=LOG_STATS",
                    &switches,
                    "-output=means[1],means[2],means[3],means[4],means[5],means[6]",
                ]),
        )?;
        Batch::parse(&log)
    }

    fn accuracy(&self, schedule: Schedule, starts: Starts) -> Result<Accuracy> {
        let mean = self.batch(schedule, starts, Query::Mean)?.means;
        let worst = self.batch(schedule, starts, Query::Worst)?.means;
        let speed_slope = if self.reverse {
            Some(self.batch(schedule, starts, Query::SpeedSlope)?.means[4])
        } else {
            None
        };
        let mut errors = mean.iter().chain(&worst).chain(&speed_slope);
        ensure!(errors.clone().all(|&x| x >= 0.0), "invalid absolute error");
        if matches!(schedule, Schedule::Events) || !self.contact {
            ensure!(
                errors.all(|&x| x < 1e-8),
                "exact flow mismatch {worst:?} {speed_slope:?}"
            );
        }
        Ok(Accuracy {
            mean,
            worst,
            speed_slope,
        })
    }

    fn verify(&self, schedule: Schedule, held_out: &mut File) -> Result<(Accuracy, bool)> {
        let original = self.accuracy(schedule, Starts::Original(POINTS))?;
        let mut passes = original.state_and_times();
        if self.contact && self.reverse {
            for (label, starts) in [
                ("phase", Starts::PhaseSweep),
                ("release-boundary", Starts::ReleaseBoundary),
            ] {
                let errors = self.accuracy(schedule, starts)?;
                write!(
                    held_out,
                    "{label}\t{}\t{}",
                    starts.count(),
                    schedule.label()
                )?;
                errors.report(held_out)?;
                writeln!(held_out)?;
                passes &= errors.state_and_times();
            }
        }
        Ok((original, passes))
    }

    fn measure(
        &self,
        args: &Args,
        samples: &mut File,
        checks: &mut File,
        held_out: &mut File,
    ) -> Result<()> {
        let count = POINTS * args.cycles;
        let label = if self.contact {
            "touchdown-release"
        } else {
            "flight"
        };
        let work = if self.reverse {
            "forward+reverse"
        } else {
            "forward"
        };
        let methods: &[Schedule] = if self.contact && self.reverse {
            &Schedule::REFINEMENT
        } else {
            &Schedule::BASIC
        };
        let accuracy = methods
            .iter()
            .map(|&schedule| self.verify(schedule, held_out))
            .collect::<Result<Vec<_>>>()?;
        let mut timings = vec![Vec::new(); methods.len()];
        for round in 0..args.rounds {
            for slot in 0..methods.len() {
                let i = (round as usize + slot) % methods.len();
                let batch = self.batch(methods[i], Starts::Original(count), Query::Timing)?;
                let time = batch.seconds * 1e6 / f64::from(count);
                timings[i].push(time);
                let method = methods[i].label();
                write!(
                    samples,
                    "{label}\t{work}\t{method}\t{round}\t{count}\t{}\t{time}",
                    batch.seconds
                )?;
                write_values(samples, &batch.means)?;
                writeln!(samples)?;
            }
        }
        let mut fastest: Option<(String, f64)> = None;
        for ((&schedule, (errors, meets)), times) in methods.iter().zip(accuracy).zip(&timings) {
            let method = schedule.label();
            let us = median(times);
            write!(checks, "{label}\t{work}\t{method}")?;
            errors.report(checks)?;
            writeln!(checks, "\t{us}")?;
            println!(
                "{label} {work} {method} median {us:.4} µs/interval  all state/time checks pass {meets}"
            );
            if matches!(schedule, Schedule::Fixed(_))
                && meets
                && fastest.as_ref().is_none_or(|(_, t)| us < *t)
            {
                fastest = Some((method, us));
            }
        }
        if let Some((method, fixed)) = fastest {
            let ratio = fixed / median(&timings[0]);
            println!(
                "{label} {work} events vs fastest passing state/time grid ({method})  {ratio:.3}x"
            );
        }
        Ok(())
    }
}

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    fs::create_dir(&args.output).context("expected a fresh benchmark output directory")?;
    let dir = args.output.canonicalize()?;
    let root = root.canonicalize()?;
    let omc = if args.omc.components().count() > 1 {
        args.omc.canonicalize()?
    } else {
        args.omc.clone()
    };
    let compiler = capture(Command::new(&omc).arg("--version"))?;
    println!("OpenModelica CPU {}", compiler.trim());
    let script =
        fs::read_to_string(root.join("examples/benchmarks/contact_sensitivity/build.mos"))?;
    let workspace = serde_json::to_string(&root)?;
    fs::write(
        dir.join("build.mos"),
        format!("root := {workspace};\n{script}"),
    )?;
    let log = capture(Command::new(&omc).current_dir(&dir).arg("build.mos"))?;
    fs::write(dir.join("build.log"), format!("{compiler}\n{log}"))?;
    ensure!(
        dir.join("ContactTiming")
            .with_extension(std::env::consts::EXE_EXTENSION)
            .is_file(),
        "OpenModelica failed to build ContactTiming\n{log}"
    );
    let outputs = "gap\tspeed\ton\toff\tgap_grad\tspeed_grad";
    let mut checks = File::create_new(dir.join("errors.tsv"))?;
    let mut held_out = File::create_new(dir.join("held-out.tsv"))?;
    let maxima = "max_gap\tmax_speed\tmax_on\tmax_off\tmax_gap_grad\tmax_speed_grad";
    let errors = format!("{outputs}\t{maxima}\tmax_dspeed_dgap\tstate_time_pass");
    writeln!(held_out, "starts\tcount\tmethod\t{errors}")?;
    writeln!(checks, "case\twork\tmethod\t{errors}\tmedian_us")?;
    let mut samples = File::create_new(dir.join("samples.tsv"))?;
    writeln!(
        samples,
        "case\twork\tmethod\tround\tcount\tseconds\tus_per_interval\t{outputs}"
    )?;
    for contact in [false, true] {
        for reverse in [false, true] {
            Case {
                dir: &dir,
                contact,
                reverse,
            }
            .measure(args, &mut samples, &mut checks, &mut held_out)?;
        }
    }
    println!(
        "Per-case accuracy and raw measurements in {}",
        dir.display()
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn compare_state_and_event_times_without_hiding_the_gradient_error() {
        let mut check = Accuracy {
            mean: [0.0; 6],
            worst: [1e-4, 0.01, 1e-4, 1e-4, 1.2, 0.01],
            speed_slope: Some(68.0),
        };
        assert!(check.state_and_times());
        for i in 0..4 {
            check.worst[i] *= 1.01;
            assert!(!check.state_and_times());
            check.worst[i] = 0.0;
        }
    }

    #[test]
    fn timer_and_outputs_must_belong_to_the_benchmark() -> Result<()> {
        let log = "time=0,means[1]=1,means[2]=2,means[3]=3,means[4]=4,means[5]=5,means[6]=6\n\
            | | 0.001s [ 0.2%] pre-initialization\n| | 0.42s [99.8%] initialization";
        let batch = Batch::parse(log)?;
        assert_eq!(batch.seconds, 0.42);
        assert_eq!(batch.means, [1., 2., 3., 4., 5., 6.]);
        assert!(Batch::parse(&log.replace("means[2]", "other")).is_err());
        assert!(Batch::parse(&log.replace("0.42s", "0s")).is_err());
        assert!(Batch::parse(&log.replace("=4,", "=NaN,")).is_err());
        Ok(())
    }
}
