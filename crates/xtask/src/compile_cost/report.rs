//! What a comparison of two binaries' compile cost found: its record, written
//! as JSON, and the table printed from it.

use serde::Serialize;
use std::fmt::Write as _;

use super::phases::{COMPARED_PHASES, COMPILE_SPAN, PhaseCost};

/// The row of what the compile-time line times, named as the gate adds it.
const LINE_ROW: &str = "compile + build";

/// A phase that ran for less than this in either binary has its instructions
/// printed without a change: a phase is good to one 10 ms slice at each
/// edge, which is 2% of a phase this long and more of a shorter one.
pub(crate) const MIN_COMPARED_PHASE_SECS: f64 = 1.0;

/// How the two binaries were built: one command, run for each.
#[derive(Debug, Clone, PartialEq, Serialize)]
pub(crate) struct Build {
    pub(crate) command: String,
    pub(crate) rustc: String,
    pub(crate) perf: String,
}

/// What one binary's counted runs of a model cost.
#[derive(Debug, Clone, PartialEq, Serialize)]
pub(crate) struct SideCost {
    /// Each counted run's instructions of what the compile-time line times,
    /// in the order the runs were made.
    pub(crate) runs: Vec<u64>,
    /// The median of `runs`: the worker's Compile span, and then Solve to
    /// the end of the last compared phase. Everything below is that run's.
    pub(crate) line: u64,
    /// The instructions from that run's start to the end of its last
    /// compared phase, the library load included.
    pub(crate) total: u64,
    /// Every instruction of that run, what follows its last phase included.
    pub(crate) whole: u64,
    /// The worker's Compile span: the end of the library load to the DAE.
    pub(crate) compile: PhaseCost,
    /// Each compared phase, in [`COMPARED_PHASES`]' order.
    pub(crate) phases: Vec<PhaseCost>,
    /// Seconds between the last progress event and the run's end.
    pub(crate) slack_secs: f64,
}

/// One stage file both binaries wrote for a model, by its SHA-256.
#[derive(Debug, Clone, PartialEq, Serialize)]
pub(crate) struct Stage {
    pub(crate) name: &'static str,
    pub(crate) base: String,
    pub(crate) head: String,
}

/// What comparing one model gave.
#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(tag = "outcome", rename_all = "snake_case")]
pub(crate) enum Outcome {
    Compared {
        base: SideCost,
        head: SideCost,
        stages: Vec<Stage>,
    },
    /// A run failed, was stopped at its time limit, or disagreed with the
    /// binary's other runs: the model has no result.
    NoResult { reason: String },
}

#[derive(Debug, Clone, PartialEq, Serialize)]
pub(crate) struct ModelReport {
    pub(crate) model: String,
    #[serde(flatten)]
    pub(crate) outcome: Outcome,
}

#[derive(Debug, Clone, PartialEq, Serialize)]
pub(crate) struct Report {
    pub(crate) base_commit: String,
    pub(crate) head_commit: String,
    pub(crate) build: Build,
    pub(crate) runs_per_binary: usize,
    pub(crate) phases: Vec<&'static str>,
    pub(crate) models: Vec<ModelReport>,
}

impl Report {
    /// The models that have no result, each with its reason.
    pub(crate) fn without_result(&self) -> Vec<String> {
        self.models
            .iter()
            .filter_map(|model| match &model.outcome {
                Outcome::NoResult { reason } => Some(format!("{}: {reason}", model.model)),
                Outcome::Compared { .. } => None,
            })
            .collect()
    }
}

/// Head's change from base, in percent of base.
fn percent_change(base: f64, head: f64) -> f64 {
    (head - base) / base * 100.0
}

/// A phase's change in percent, when the phase ran long enough in both
/// binaries for its edges not to decide it.
pub(crate) fn phase_change(base: PhaseCost, head: PhaseCost) -> Option<f64> {
    let long_enough = base.seconds.min(head.seconds) >= MIN_COMPARED_PHASE_SECS;
    (long_enough && base.instructions > 0.0)
        .then(|| percent_change(base.instructions, head.instructions))
}

/// Instructions in units of 10^9.
fn giga(instructions: f64) -> f64 {
    instructions / 1e9
}

fn row(text: &mut String, name: &str, base: f64, head: f64, change: Option<f64>) {
    let change = change.map_or("short".to_string(), |percent| format!("{percent:+.1}%"));
    let (base, head) = (giga(base), giga(head));
    let _ = writeln!(text, "  {name:<16}{base:>12.3}{head:>12.3}{change:>10}");
}

/// The table of a comparison.
pub(crate) fn render(report: &Report) -> String {
    let mut text = String::new();
    let _ = writeln!(
        text,
        "Compile cost in user instructions (G = 10^9): the median of {} cold runs per binary",
        report.runs_per_binary
    );
    let _ = writeln!(text, "base {}", report.base_commit);
    let _ = writeln!(text, "head {}", report.head_commit);
    let _ = writeln!(text, "built with `{}`", report.build.command);
    let _ = writeln!(text, "{}; {}", report.build.rustc, report.build.perf);
    let _ = writeln!(
        text,
        "`{LINE_ROW}` is what the compile-time line times, the `{COMPILE_SPAN}` span and then \
         Solve to the end of the last phase, without the library load; \
         `{COMPILE_SPAN}` is the worker's own span, the end of the library load to the DAE; \
         phases: {}",
        report.phases.join(", ")
    );
    for model in &report.models {
        let _ = writeln!(text, "\n{}", model.model);
        let (base, head, stages) = match &model.outcome {
            Outcome::NoResult { reason } => {
                let _ = writeln!(text, "  no result: {reason}");
                continue;
            }
            Outcome::Compared { base, head, stages } => (base, head, stages),
        };
        let stages: Vec<String> = stages
            .iter()
            .map(|stage| {
                let verdict = if stage.base == stage.head {
                    "same"
                } else {
                    "differs"
                };
                format!("{} {verdict}", stage.name)
            })
            .collect();
        let _ = writeln!(text, "  stage files: {}", stages.join(", "));
        let _ = writeln!(
            text,
            "  {:<16}{:>12}{:>12}{:>10}",
            "phase", "base G", "head G", "change"
        );
        let (base_line, head_line) = (base.line as f64, head.line as f64);
        row(
            &mut text,
            LINE_ROW,
            base_line,
            head_line,
            Some(percent_change(base_line, head_line)),
        );
        for (index, phase) in COMPARED_PHASES.iter().enumerate() {
            let (base, head) = (base.phases[index], head.phases[index]);
            row(
                &mut text,
                phase,
                base.instructions,
                head.instructions,
                phase_change(base, head),
            );
        }
        row(
            &mut text,
            COMPILE_SPAN,
            base.compile.instructions,
            head.compile.instructions,
            phase_change(base.compile, head.compile),
        );
        let _ = writeln!(
            text,
            "  every edge can be early by up to {:.2} s (base) and {:.2} s (head): the time from \
             the last progress event to the run's end",
            base.slack_secs, head.slack_secs
        );
    }
    text
}

#[cfg(test)]
mod tests {
    use super::*;

    fn phase(giga: f64, seconds: f64) -> PhaseCost {
        PhaseCost {
            instructions: giga * 1e9,
            seconds,
        }
    }

    /// A side whose every phase costs `giga` over `seconds`, except the
    /// first, which costs `first` over the same time. Its Compile span costs
    /// `first` and four phases, over four phases' time.
    fn side(first: f64, giga: f64, seconds: f64, total: u64) -> SideCost {
        let mut phases = vec![phase(giga, seconds); COMPARED_PHASES.len()];
        phases[0] = phase(first, seconds);
        SideCost {
            runs: vec![total, total + 1, total + 2],
            line: total + 1,
            total: total + 7,
            whole: 2 * total,
            compile: phase(first + 4.0 * giga, 4.0 * seconds),
            phases,
            slack_secs: 1.25,
        }
    }

    fn report(models: Vec<ModelReport>) -> Report {
        Report {
            base_commit: "b".repeat(40),
            head_commit: "a".repeat(40),
            build: Build {
                command: "cargo build --locked".to_string(),
                rustc: "rustc 1.95.0".to_string(),
                perf: "perf version 7.2.10".to_string(),
            },
            runs_per_binary: 3,
            phases: COMPARED_PHASES.to_vec(),
            models,
        }
    }

    fn compared(base: SideCost, head: SideCost) -> ModelReport {
        ModelReport {
            model: "Lib.Model".to_string(),
            outcome: Outcome::Compared {
                base,
                head,
                stages: vec![
                    Stage {
                        name: "DAE",
                        base: "11".to_string(),
                        head: "11".to_string(),
                    },
                    Stage {
                        name: "Solve model",
                        base: "22".to_string(),
                        head: "33".to_string(),
                    },
                ],
            },
        }
    }

    #[test]
    fn a_long_phase_has_a_change_and_a_short_one_has_none() {
        assert_eq!(phase_change(phase(2.0, 1.0), phase(3.0, 1.5)), Some(50.0));
        assert_eq!(phase_change(phase(2.0, 0.99), phase(3.0, 1.5)), None);
        assert_eq!(phase_change(phase(2.0, 1.5), phase(3.0, 0.99)), None);
        assert_eq!(phase_change(phase(0.0, 2.0), phase(3.0, 2.0)), None);
    }

    #[test]
    fn the_table_gives_what_the_line_times_each_phase_and_the_compile_span() {
        let model = compared(
            side(4.0, 2.0, 1.5, 20_000_000_000),
            side(5.0, 2.0, 1.5, 21_000_000_000),
        );
        let text = render(&report(vec![model]));
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines[1], format!("base {}", "b".repeat(40)));
        assert_eq!(lines[2], format!("head {}", "a".repeat(40)));
        assert_eq!(lines[3], "built with `cargo build --locked`");
        assert_eq!(lines[7], "Lib.Model");
        assert_eq!(lines[8], "  stage files: DAE same, Solve model differs");
        assert_eq!(
            lines[10],
            "  compile + build       20.000      21.000     +5.0%"
        );
        assert_eq!(
            lines[11],
            "  SourceRootLoad         4.000       5.000    +25.0%"
        );
        assert_eq!(
            lines[12],
            "  Instantiate            2.000       2.000     +0.0%"
        );
        assert_eq!(
            lines[18],
            "  Compile               12.000      13.000     +8.3%"
        );
        assert_eq!(
            lines[19],
            "  every edge can be early by up to 1.25 s (base) and 1.25 s (head): the time from \
             the last progress event to the run's end"
        );
        assert_eq!(lines.len(), 20);
    }

    #[test]
    fn a_short_span_is_printed_without_a_change_but_what_the_line_times_has_one() {
        let model = compared(
            side(0.04, 0.02, 0.2, 300_000_000),
            side(0.05, 0.02, 0.2, 330_000_000),
        );
        let text = render(&report(vec![model]));
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(
            lines[5],
            "`compile + build` is what the compile-time line times, the `Compile` span and then \
             Solve to the end of the last phase, without the library load; `Compile` is the \
             worker's own span, the end of the library load to the DAE; \
             phases: SourceRootLoad, Instantiate, Typecheck, Flatten, ToDae, Solve, SimBuild"
        );
        assert_eq!(
            lines[10],
            "  compile + build        0.300       0.330    +10.0%"
        );
        assert_eq!(
            lines[11],
            "  SourceRootLoad         0.040       0.050     short"
        );
        assert_eq!(
            lines[18],
            "  Compile                0.120       0.130     short"
        );
    }

    #[test]
    fn a_model_without_a_result_is_listed_with_its_reason() {
        let stopped = ModelReport {
            model: "Lib.Slow".to_string(),
            outcome: Outcome::NoResult {
                reason: "head run 2 was stopped at 900 s".to_string(),
            },
        };
        let model = compared(side(4.0, 2.0, 1.5, 20), side(4.0, 2.0, 1.5, 20));
        let report = report(vec![model, stopped]);
        assert_eq!(
            report.without_result(),
            ["Lib.Slow: head run 2 was stopped at 900 s"]
        );
        let text = render(&report);
        assert!(
            text.ends_with("\nLib.Slow\n  no result: head run 2 was stopped at 900 s\n"),
            "{text}"
        );
    }

    #[test]
    fn the_record_names_both_commits_the_build_and_each_outcome() {
        let stopped = ModelReport {
            model: "Lib.Slow".to_string(),
            outcome: Outcome::NoResult {
                reason: "stopped".to_string(),
            },
        };
        let model = compared(side(4.0, 2.0, 1.5, 20), side(5.0, 2.0, 1.5, 30));
        let record = serde_json::to_value(report(vec![model, stopped])).unwrap();
        assert_eq!(record["base_commit"], "b".repeat(40));
        assert_eq!(record["head_commit"], "a".repeat(40));
        assert_eq!(record["build"]["command"], "cargo build --locked");
        assert_eq!(record["runs_per_binary"], 3);
        assert_eq!(record["phases"][5], "Solve");
        assert_eq!(record["models"][0]["outcome"], "compared");
        assert_eq!(record["models"][0]["base"]["runs"][2], 22);
        assert_eq!(record["models"][0]["head"]["line"], 31);
        assert_eq!(record["models"][0]["head"]["total"], 37);
        assert_eq!(record["models"][0]["head"]["phases"][0]["seconds"], 1.5);
        assert_eq!(record["models"][0]["stages"][1]["head"], "33");
        assert_eq!(record["models"][1]["outcome"], "no_result");
        assert_eq!(record["models"][1]["reason"], "stopped");
    }
}
