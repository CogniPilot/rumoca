//! What a comparison of two binaries' compile cost found: its record, written
//! as JSON, and the table printed from it.

use serde::Serialize;
use std::fmt::Write as _;

use super::phases::{COMPARED_PHASES, PhaseCost};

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
    /// Each counted run's instructions, in the order the runs were made.
    pub(crate) runs: Vec<u64>,
    /// The instructions of the run with the median total; the phases and the
    /// slack are that run's.
    pub(crate) total: u64,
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

/// The first and last phase of the front end: the model's own compile, after
/// the library is loaded and before Solve.
const FRONT_END: [&str; 2] = ["Instantiate", "ToDae"];

/// The front end as one cost: where a change that stops before Solve shows
/// whole, and what a hand count of one model's compile measures.
fn front_end(phases: &[PhaseCost]) -> PhaseCost {
    let at = |name: &str| COMPARED_PHASES.iter().position(|phase| *phase == name);
    let (Some(first), Some(last)) = (at(FRONT_END[0]), at(FRONT_END[1])) else {
        return PhaseCost::default();
    };
    phases
        .iter()
        .take(last + 1)
        .skip(first)
        .fold(PhaseCost::default(), |sum, phase| PhaseCost {
            instructions: sum.instructions + phase.instructions,
            seconds: sum.seconds + phase.seconds,
        })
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
        "phases: {}; `front end` is {} through {}; `whole run` is every instruction of the run, \
         what follows the last phase included",
        report.phases.join(", "),
        FRONT_END[0],
        FRONT_END[1]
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
        let (front_base, front_head) = (front_end(&base.phases), front_end(&head.phases));
        row(
            &mut text,
            "front end",
            front_base.instructions,
            front_head.instructions,
            phase_change(front_base, front_head),
        );
        let (base, head) = (base.total as f64, head.total as f64);
        row(
            &mut text,
            "whole run",
            base,
            head,
            Some(percent_change(base, head)),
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
    /// first, which costs `first` over the same time.
    fn side(first: f64, giga: f64, seconds: f64, total: u64) -> SideCost {
        let mut phases = vec![phase(giga, seconds); COMPARED_PHASES.len()];
        phases[0] = phase(first, seconds);
        SideCost {
            runs: vec![total, total + 1, total + 2],
            total: total + 1,
            phases,
            slack_secs: 0.004,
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
    fn the_table_gives_each_phase_and_the_whole_run() {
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
            "  SourceRootLoad         4.000       5.000    +25.0%"
        );
        assert_eq!(
            lines[11],
            "  Instantiate            2.000       2.000     +0.0%"
        );
        assert_eq!(
            lines[17],
            "  front end              8.000       8.000     +0.0%"
        );
        assert_eq!(
            lines[18],
            "  whole run             20.000      21.000     +5.0%"
        );
        assert_eq!(lines.len(), 19);
    }

    #[test]
    fn the_front_end_is_instantiate_through_to_dae_without_load_or_solve() {
        let mut phases = vec![phase(1.0, 1.0); COMPARED_PHASES.len()];
        phases[0] = phase(100.0, 9.0);
        phases[5] = phase(50.0, 9.0);
        assert_eq!(front_end(&phases), phase(4.0, 4.0));
    }

    #[test]
    fn a_short_phase_is_printed_without_a_change_but_the_whole_run_has_one() {
        let model = compared(
            side(0.04, 0.02, 0.2, 300_000_000),
            side(0.05, 0.02, 0.2, 330_000_000),
        );
        let text = render(&report(vec![model]));
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(
            lines[5],
            "phases: SourceRootLoad, Instantiate, Typecheck, Flatten, ToDae, Solve, SimBuild; \
             `front end` is Instantiate through ToDae; `whole run` is every instruction of the \
             run, what follows the last phase included"
        );
        assert_eq!(
            lines[10],
            "  SourceRootLoad         0.040       0.050     short"
        );
        assert_eq!(
            lines[17],
            "  front end              0.080       0.080     short"
        );
        assert_eq!(
            lines[18],
            "  whole run              0.300       0.330    +10.0%"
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
        assert_eq!(record["models"][0]["head"]["total"], 31);
        assert_eq!(record["models"][0]["head"]["phases"][0]["seconds"], 1.5);
        assert_eq!(record["models"][0]["stages"][1]["head"], "33");
        assert_eq!(record["models"][1]["outcome"], "no_result");
        assert_eq!(record["models"][1]["reason"], "stopped");
    }
}
