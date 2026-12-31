//! Retain every sample. Show both wins and losses on the job summary.

use std::collections::BTreeMap;
use std::fmt::Write;
use std::fs;
use std::path::Path;
use std::process::Command;

use serde::Serialize;

use crate::measure::{Phase, Timing, median};
use crate::problems::{Case, Family};

#[derive(Serialize)]
struct Report<'a> {
    format_version: u32,
    revision: Option<String>,
    rustc: Option<String>,
    cpu: Option<String>,
    architecture: &'static str,
    os: &'static str,
    references: BTreeMap<&'static str, &'static str>,
    rounds: usize,
    fixed_repeats: Option<u32>,
    timings: &'a [Timing],
}

fn version(name: &str) -> &'static str {
    let wanted = format!("name = \"{name}\"");
    include_str!("../Cargo.lock")
        .split("[[package]]")
        .find_map(|block| {
            let mut lines = block.trim().lines();
            if lines.next()? != wanted {
                return None;
            }
            lines
                .next()?
                .strip_prefix("version = \"")?
                .strip_suffix('"')
        })
        .expect("benchmark dependency in the locked manifest")
}

fn read(program: &str, args: &[&str]) -> Option<String> {
    let output = Command::new(program).args(args).output().ok()?;
    output
        .status
        .success()
        .then(|| String::from_utf8_lossy(&output.stdout).trim().to_owned())
}

pub fn write(
    output: &Path,
    rounds: usize,
    fixed_repeats: Option<u32>,
    timings: &[Timing],
) -> std::io::Result<()> {
    let report = Report {
        format_version: 1,
        revision: read("git", &["rev-parse", "HEAD"]),
        rustc: read("rustc", &["-Vv"]),
        cpu: fs::read_to_string("/proc/cpuinfo")
            .ok()
            .and_then(|contents| {
                contents.lines().find_map(|line| {
                    let (key, value) = line.split_once(':')?;
                    (key.trim() == "model name").then(|| value.trim().to_owned())
                })
            }),
        architecture: std::env::consts::ARCH,
        os: std::env::consts::OS,
        references: ["faer", "nalgebra"]
            .map(|name| (name, version(name)))
            .into(),
        rounds,
        fixed_repeats,
        timings,
    };
    fs::create_dir_all(output)?;
    fs::write(
        output.join("report.json"),
        serde_json::to_vec_pretty(&report)?,
    )?;
    let summary = summary(timings, rounds);
    fs::write(output.join("summary.md"), &summary)?;
    print!("{summary}");
    Ok(())
}

fn summary(timings: &[Timing], rounds: usize) -> String {
    let mut groups = BTreeMap::<_, Vec<(Case, f64)>>::new();
    let mut cases = 0;
    let mut max_residual = 0_f64;
    let mut max_error = 0_f64;
    for row in timings {
        cases += usize::from(row.phase == Phase::EndToEnd);
        for m in &row.participants {
            max_residual = max_residual.max(m.accuracy.scaled_residual);
            max_error = max_error.max(m.accuracy.relative_solution_error);
            if m.name != "Rumoca" {
                groups
                    .entry((row.case.family, row.phase, m.name))
                    .or_default()
                    .push((row.case, m.speedup));
            }
        }
    }
    let mut out = format!(
        "## Linear algebra\n\n{cases} cases, {rounds} rounds, one thread per solver. \
        Speedup is reference time divided by Rumoca time. Values above 1 favor Rumoca.\n\n\
        Maximum scaled residual across all solvers {max_residual:.2e}. \
        Maximum relative solution error {max_error:.2e}.\n\n\
        | Operation | Phase | Reference | Rumoca faster | Median speedup | Lowest speedup | Case at lowest speedup |\n\
        | --- | --- | --- | ---: | ---: | ---: | --- |\n"
    );
    for ((family, phase, name), values) in groups {
        let speeds = values.iter().map(|(_, r)| *r).collect::<Vec<_>>();
        let wins = speeds.iter().filter(|&&r| r > 1.).count();
        let (case, worst) = values.iter().min_by(|x, y| x.1.total_cmp(&y.1)).unwrap();
        writeln!(
            out,
            "| {} | {} | {name} | {wins}/{} | {:.2}× | {worst:.2}× | {:?} {}×{} |",
            family.label(),
            phase.label(),
            values.len(),
            median(&speeds),
            case.pattern,
            case.rows,
            case.columns
        )
        .unwrap();
    }
    out.push_str(
        "\nSparse LU uses general row-pivoted factorization. nalgebra has no matching sparse LU. \
        The artifact includes every sample, solver version, residual and relative error.\n",
    );
    out
}

impl Family {
    fn label(self) -> &'static str {
        match self {
            Self::DenseLu => "Dense LU",
            Self::SparseLu => "Sparse LU",
            Self::ThinSvd => "Thin SVD",
        }
    }
}

impl Phase {
    fn label(self) -> &'static str {
        match self {
            Self::Setup => "Pattern setup",
            Self::Factor => "Factor",
            Self::Solve => "Reuse factors",
            Self::EndToEnd => "End to end",
        }
    }
}
