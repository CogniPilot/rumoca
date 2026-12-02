use std::collections::BTreeMap;
use std::env;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

use anyhow::{Context, Result, ensure};
use clap::{Args, ValueEnum};
use serde::Serialize;

use super::build::Tools;
use super::{RUN_TIMEOUT, directory, median, sha256, write_json};
use crate::process;

#[derive(Args)]
pub struct Options {
    #[arg(long, default_value = "target/collision-distance")]
    output: PathBuf,
    #[arg(long, default_values = ["openmodelica", "rumoca", "parry", "mujoco", "bullet", "coal"])]
    engine: Vec<Engine>,
    #[arg(long, default_value_t = 200, value_parser = clap::value_parser!(u32).range(1..))]
    repetitions: u32,
    #[arg(long, default_value_t = 7, value_parser = clap::value_parser!(u32).range(1..))]
    samples: u32,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, ValueEnum)]
enum Engine {
    Openmodelica,
    Rumoca,
    /// Rumoca FMI adapter compiled and linked together with -flto.
    RumocaLto,
    Parry,
    Mujoco,
    Bullet,
    Coal,
}

impl Engine {
    fn label(self) -> &'static str {
        match self {
            Self::Openmodelica => "OpenModelica",
            Self::Rumoca => "Rumoca",
            Self::RumocaLto => "Rumoca LTO",
            Self::Parry => "Parry",
            Self::Mujoco => "MuJoCo",
            Self::Bullet => "Bullet",
            Self::Coal => "Coal",
        }
    }

    fn build(self, tools: &Tools<'_>, path: &Path) -> Result<bool> {
        match self {
            Self::Openmodelica => tools.modelica_distance(path)?,
            Self::Rumoca | Self::RumocaLto => {
                tools.rumoca_distance(path, self == Self::RumocaLto)?
            }
            Self::Parry => tools.rust("parry-collision-bench", path)?,
            Self::Mujoco => tools.mujoco("mujoco/query.c", path)?,
            Self::Bullet => return Ok(!tools.bullet("bullet/query.cpp", path)?),
            Self::Coal => tools.coal(path)?,
        }
        Ok(false)
    }
}

#[derive(Serialize)]
struct Report {
    host: String,
    revision: Option<String>,
    fixture_precision: &'static str,
    timing_unit: &'static str,
    repetitions: u32,
    groups: BTreeMap<&'static str, Group>,
}

#[derive(Serialize)]
struct Group {
    cases: usize,
    sha256: String,
    engines: BTreeMap<&'static str, Measurement>,
}

#[derive(Serialize)]
struct Measurement {
    precision: &'static str,
    absolute_tolerance_m: f64,
    relative_tolerance: f64,
    times: Vec<f64>,
    max_error_m: f64,
    median: f64,
}

impl Measurement {
    fn new(single: bool) -> Self {
        let (precision, absolute_tolerance_m, relative_tolerance) = if single {
            ("binary32", 1e-5, 5e-7)
        } else {
            ("binary64", 1e-12, 1e-12)
        };
        Self {
            precision,
            absolute_tolerance_m,
            relative_tolerance,
            times: Vec::new(),
            max_error_m: 0.0,
            median: 0.0,
        }
    }

    fn sample(
        &mut self,
        executable: &Path,
        repetitions: u32,
        input: &str,
        expected: &[f64],
    ) -> Result<()> {
        let output = process::run(
            Command::new(executable).arg(repetitions.to_string()),
            input.as_bytes(),
            RUN_TIMEOUT,
        )?;
        let actual = std::str::from_utf8(&output.stdout)?
            .lines()
            .collect::<Vec<_>>();
        ensure!(
            actual.len() == expected.len(),
            "adapter returned {} of {} gaps",
            actual.len(),
            expected.len()
        );
        for (index, (actual, expected)) in actual.into_iter().zip(expected).enumerate() {
            let actual: f64 = actual.parse()?;
            let error = (actual - expected).abs();
            let tolerance = self
                .absolute_tolerance_m
                .max(self.relative_tolerance * actual.abs().max(expected.abs()));
            ensure!(
                actual.is_finite() && error <= tolerance,
                "case {} expected {expected:.17e}, got {actual:.17e}",
                index + 1
            );
            self.max_error_m = self.max_error_m.max(error);
        }
        let stderr = std::str::from_utf8(&output.stderr)?;
        let timing = stderr
            .lines()
            .find_map(|line| {
                let (_, value) = line
                    .split_once("ns_per_query=")
                    .or_else(|| line.split_once("ns/query:"))?;
                value.split_whitespace().next()?.parse::<f64>().ok()
            })
            .with_context(|| format!("adapter missing query time: {stderr}"))?;
        ensure!(
            timing.is_finite() && timing > 0.0,
            "nonpositive or nonfinite query time"
        );
        self.times.push(timing);
        Ok(())
    }
}

pub fn run(tools: &Tools<'_>, options: Options) -> Result<()> {
    let output = directory(&options.output)?;
    let paths = directory(&output.join("adapters"))?;
    let mut engines = Vec::new();
    for engine in options.engine {
        let name = engine.label();
        ensure!(
            !engines.iter().any(|(seen, _, _)| *seen == name),
            "duplicate engine {name}"
        );
        let path = paths.join(name);
        eprintln!("Building {name}");
        let single = engine
            .build(tools, &path)
            .with_context(|| format!("build {name}"))?;
        engines.push((name, path, single));
    }
    let mut report = Report {
        host: format!("{}-{}", env::consts::OS, env::consts::ARCH),
        revision: env::var("GITHUB_SHA").ok(),
        fixture_precision: "binary64",
        timing_unit: "ns/query",
        repetitions: options.repetitions,
        groups: BTreeMap::new(),
    };
    for (kind, boxes) in [("sphere_sphere", false), ("sphere_box", true)] {
        let input = fs::read_to_string(tools.source.join(format!("fixtures/{kind}.txt")))?;
        let expected = input
            .lines()
            .map(|line| gap(line, kind, boxes))
            .collect::<Result<Vec<_>>>()?;
        ensure!(
            expected.len() == 521,
            "unexpected fixture row count for {kind}"
        );
        let mut group = Group {
            cases: expected.len(),
            sha256: sha256(input.as_bytes()),
            engines: engines
                .iter()
                .map(|(name, _, single)| (*name, Measurement::new(*single)))
                .collect(),
        };
        for sample in 0..options.samples as usize {
            for index in 0..engines.len() {
                let (name, path, _) = &engines[(sample + index) % engines.len()];
                group
                    .engines
                    .get_mut(name)
                    .unwrap()
                    .sample(path, options.repetitions, &input, &expected)
                    .with_context(|| format!("{name} {kind} sample {}", sample + 1))?;
            }
        }
        for (name, data) in &mut group.engines {
            data.median = median(&data.times);
            println!(
                "{kind:14} {name:12} {:4} cases  {:10.2} ns/query  max gap error {:.3e} m",
                group.cases, data.median, data.max_error_m
            );
        }
        report.groups.insert(kind, group);
    }
    write_json(&output.join("results.json"), &report)
}

fn gap(line: &str, kind: &str, boxes: bool) -> Result<f64> {
    let mut fields = line.split_whitespace();
    ensure!(
        fields.next() == Some(kind),
        "unexpected query in {kind} corpus"
    );
    let values = fields
        .map(str::parse::<f64>)
        .collect::<std::result::Result<Vec<_>, _>>()?;
    ensure!(
        values.len() == if boxes { 10 } else { 8 },
        "wrong query field count"
    );
    ensure!(
        values.iter().all(|v| v.is_finite()),
        "nonfinite fixture input"
    );
    let delta = std::array::from_fn::<_, 3, _>(|i| (values[i] - values[i + 4]).abs());
    if boxes {
        let d = std::array::from_fn::<_, 3, _>(|i| delta[i] - values[i + 7]);
        let outside = d.map(|x| x.max(0.0));
        let inside = d.into_iter().fold(f64::NEG_INFINITY, f64::max).min(0.0);
        Ok(norm(outside) + inside - values[3])
    } else {
        Ok(norm(delta) - (values[3] + values[7]))
    }
}

pub(super) fn norm(v: [f64; 3]) -> f64 {
    v[0].hypot(v[1]).hypot(v[2])
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn independent_gap_oracle_covers_tangency_and_containment() {
        assert_eq!(
            gap("sphere_sphere 0 0 0 1 2 0 0 1", "sphere_sphere", false).unwrap(),
            0.0
        );
        assert_eq!(
            gap("sphere_box 0 0 0 0.25 0 0 0 2 1 3", "sphere_box", true).unwrap(),
            -1.25
        );
        assert_eq!(
            gap("sphere_box 4 5 0 1 0 0 0 1 1 1", "sphere_box", true).unwrap(),
            4.0
        );
    }
}
