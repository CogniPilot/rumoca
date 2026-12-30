//! `cargo xtask repo compile-ceilings library`: hold every runnable model of
//! the Rumoca library to the same source-to-first-step line as the MSL.
//!
//! The runnable models are the classes under `Rumoca` that declare an
//! `experiment` annotation, as the compiler itself lists them
//! (`rumoca compile --list-experiments`). Each is timed cold, in its own
//! process with its own empty cache, by `rumoca sim bench`: the front end
//! through the DAE (`compile_seconds`) plus Solve lowering and the native
//! build (`prepare_seconds`). The verdict is the one the MSL gate uses
//! ([`CompileCeilings`]), from the one exception table.
//!
//! This runner has no reference-runner calibration, so seconds are judged
//! raw (runner speed 1): on a runner slower than the reference the line is
//! stricter, never looser. A model still compiling at its limit times
//! [`SPEED_BOUNDS`]'s slowest factor is stopped and fails, so a
//! minutes-long compile costs the job at most that long. An entry of the
//! table for a `Rumoca` model the library no longer lists fails too, so the
//! table only shrinks.

use anyhow::{Context, Result, bail};
use clap::Args;
use rumoca_msl_quality::compile_ceiling::{
    COMPILE_CEILINGS_FILE_REL, CompileCeilings, CompileObservation, Ending,
};
use rumoca_msl_quality::speed::SPEED_BOUNDS;
use serde::Serialize;
use std::collections::BTreeSet;
use std::fs::File;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::time::{Duration, Instant};

/// The library package, relative to the repository root.
const LIBRARY_PACKAGE_REL: &str = "modelica/Rumoca/package.mo";
/// The source root that holds the library, relative to the repository root.
const LIBRARY_SOURCE_ROOT_REL: &str = "modelica";
/// The library's top-level package: the listing is scoped to it.
const LIBRARY_PACKAGE: &str = "Rumoca";
/// How the runner's speed enters the verdict.
const RAW_SPEED: f64 = 1.0;

#[derive(Debug, Args, Clone)]
pub(crate) struct LibraryCompileTimesArgs {
    /// The `rumoca` binary to time (a release build).
    #[arg(long, value_name = "FILE")]
    rumoca: PathBuf,
    /// Source root of the Modelica Standard Library the models use.
    #[arg(long, value_name = "DIR")]
    msl: PathBuf,
    /// Also write the table as JSON to this file.
    #[arg(long, value_name = "FILE")]
    report: Option<PathBuf>,
    /// Print the table and the verdicts without failing, to record a table.
    #[arg(long)]
    report_only: bool,
    /// Time only the models whose name contains this text.
    #[arg(long, value_name = "TEXT")]
    filter: Option<String>,
}

/// What one cold timing of a model gave.
#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(tag = "outcome", rename_all = "snake_case")]
enum Timing {
    /// Reached its first step.
    Timed { front_end: f64, build: f64 },
    /// Still compiling when it was stopped.
    Stopped { after: f64 },
    /// Refused or failed before its first step; not a compile-time verdict.
    Failed { reason: String },
}

impl Timing {
    /// Source-to-first-step seconds the verdict judges, if the model got far
    /// enough to have one. A stopped model is judged at the time it was
    /// stopped, which is over its limit by construction.
    fn seconds(&self) -> Option<f64> {
        match self {
            Self::Timed { front_end, build } => Some(front_end + build),
            Self::Stopped { after } => Some(*after),
            Self::Failed { .. } => None,
        }
    }
}

#[derive(Debug, Serialize)]
struct Row {
    model: String,
    #[serde(flatten)]
    timing: Timing,
}

pub(crate) fn run(args: LibraryCompileTimesArgs, root: &Path) -> Result<()> {
    let table = CompileCeilings::load(&root.join(COMPILE_CEILINGS_FILE_REL))
        .map_err(|why| anyhow::anyhow!("{COMPILE_CEILINGS_FILE_REL}: {why}"))?;

    let listed = list_models(&args, root)?;
    let stale = stale_entries(&table, &listed);
    let models: Vec<String> = listed
        .into_iter()
        .filter(|model| {
            args.filter
                .as_ref()
                .is_none_or(|text| model.contains(text.as_str()))
        })
        .collect();
    if models.is_empty() {
        bail!("no runnable {LIBRARY_PACKAGE} models to time");
    }
    println!(
        "Timing {} runnable {LIBRARY_PACKAGE} models cold, source to first step, raw seconds \
         on this runner (no reference-runner calibration)",
        models.len()
    );

    let mut rows = Vec::with_capacity(models.len());
    for model in models {
        let stop_after = table.limit(&model) * SPEED_BOUNDS.1;
        let timing = time_model(&args, root, &model, stop_after)?;
        println!("  {}", describe(&model, &timing));
        rows.push(Row { model, timing });
    }

    rows.sort_by(|a, b| {
        let key = |row: &Row| row.timing.seconds().unwrap_or(f64::NEG_INFINITY);
        key(b)
            .total_cmp(&key(a))
            .then_with(|| a.model.cmp(&b.model))
    });
    println!("\nSlowest first (front end + build = total):");
    for row in &rows {
        println!("  {}", describe(&row.model, &row.timing));
    }
    if let Some(path) = &args.report {
        std::fs::write(path, serde_json::to_string_pretty(&rows)?)
            .with_context(|| format!("write {}", path.display()))?;
    }

    let observations = observations(&rows);
    let mut outcome = table.judge(&observations);
    outcome.failures.extend(stale);
    for removable in &outcome.removable {
        println!("warning: {removable}");
    }
    for unable in &outcome.cannot_finish {
        println!("cannot finish: {unable}");
    }
    let failed: Vec<&Row> = rows
        .iter()
        .filter(|row| matches!(row.timing, Timing::Failed { .. }))
        .collect();
    if !failed.is_empty() {
        println!(
            "\n{} models did not reach a first step (no compile-time verdict):",
            failed.len()
        );
        for row in failed {
            println!("  {}", describe(&row.model, &row.timing));
        }
    }
    if outcome.failures.is_empty() {
        println!("\nEvery timed model is within its limit.");
        return Ok(());
    }
    println!("\nOver the line ({}):", outcome.failures.len());
    for failure in &outcome.failures {
        println!("  {failure}");
    }
    if args.report_only {
        return Ok(());
    }
    bail!(
        "{} Rumoca library compile-time checks failed; speed the models up or list them in \
         {COMPILE_CEILINGS_FILE_REL} only with the owner's approval, and remove the entries of \
         models that are gone",
        outcome.failures.len()
    )
}

/// Table entries for library models the library no longer lists: a renamed
/// or removed model must leave the table, which only shrinks.
fn stale_entries(table: &CompileCeilings, listed: &[String]) -> Vec<String> {
    let listed: BTreeSet<&str> = listed.iter().map(String::as_str).collect();
    let prefix = format!("{LIBRARY_PACKAGE}.");
    table
        .models
        .keys()
        .chain(table.cannot_finish.keys())
        .filter(|model| model.starts_with(&prefix) && !listed.contains(model.as_str()))
        .map(|model| {
            format!(
                "{model}: listed in {COMPILE_CEILINGS_FILE_REL} but not a runnable \
                 {LIBRARY_PACKAGE} model; remove the entry"
            )
        })
        .collect()
}

/// The verdict's input: every model that reached a first step or was
/// stopped, judged raw.
fn observations(rows: &[Row]) -> Vec<CompileObservation> {
    rows.iter()
        .filter_map(|row| {
            let ended = matches!(row.timing, Timing::Stopped { .. })
                .then(|| Ending::Stopped("its compile".to_string()));
            row.timing.seconds().map(|seconds| CompileObservation {
                model: row.model.clone(),
                seconds,
                speed: Ok(RAW_SPEED),
                ended,
            })
        })
        .collect()
}

fn describe(model: &str, timing: &Timing) -> String {
    match timing {
        Timing::Timed { front_end, build } => format!(
            "{model}: {front_end:.2} + {build:.2} = {:.2} s",
            front_end + build
        ),
        Timing::Stopped { after } => {
            format!("{model}: stopped, still compiling after {after:.2} s")
        }
        Timing::Failed { reason } => format!("{model}: did not reach a first step: {reason}"),
    }
}

/// The library's own common arguments: its package and both source roots.
fn library_args(args: &LibraryCompileTimesArgs, root: &Path) -> Vec<std::ffi::OsString> {
    vec![
        root.join(LIBRARY_PACKAGE_REL).into(),
        "--source-root".into(),
        root.join(LIBRARY_SOURCE_ROOT_REL).into(),
        "--source-root".into(),
        args.msl.clone().into(),
    ]
}

fn list_models(args: &LibraryCompileTimesArgs, root: &Path) -> Result<Vec<String>> {
    let output = Command::new(&args.rumoca)
        .env_remove("MODELICAPATH")
        .arg("compile")
        .args(library_args(args, root))
        .args(["--model", LIBRARY_PACKAGE, "--list-experiments"])
        .output()
        .with_context(|| format!("run {}", args.rumoca.display()))?;
    if !output.status.success() {
        bail!(
            "listing the runnable {LIBRARY_PACKAGE} models failed:\n{}",
            String::from_utf8_lossy(&output.stderr)
        );
    }
    Ok(parse_model_list(&String::from_utf8_lossy(&output.stdout)))
}

fn parse_model_list(stdout: &str) -> Vec<String> {
    stdout
        .lines()
        .map(str::trim)
        .filter(|line| !line.is_empty())
        .map(str::to_string)
        .collect()
}

fn time_model(
    args: &LibraryCompileTimesArgs,
    root: &Path,
    model: &str,
    stop_after: f64,
) -> Result<Timing> {
    let cache = tempfile::tempdir().context("create a cold cache directory")?;
    // The output goes to files, not pipes: a pipe nobody reads while the
    // child runs would block it once full, and it would look stuck.
    let output = tempfile::tempdir().context("create a directory for the output")?;
    let (stdout_path, stderr_path) = (output.path().join("stdout"), output.path().join("stderr"));
    let mut command = Command::new(&args.rumoca);
    command
        .env_remove("MODELICAPATH")
        .args(["sim", "bench"])
        .args(library_args(args, root))
        .args([
            "--model",
            model,
            "--iterations",
            "1",
            "--warmups",
            "0",
            "--t-end",
            "0",
        ])
        .arg("--cache-dir")
        .arg(cache.path())
        .arg("--json")
        .stdout(Stdio::from(File::create(&stdout_path)?))
        .stderr(Stdio::from(File::create(&stderr_path)?));
    #[cfg(unix)]
    {
        // Its own process group, so stopping it also stops the native build.
        use std::os::unix::process::CommandExt;
        command.process_group(0);
    }
    let mut child = command
        .spawn()
        .with_context(|| format!("run {}", args.rumoca.display()))?;
    let started = Instant::now();
    let deadline = Duration::from_secs_f64(stop_after);
    let status = loop {
        if let Some(status) = child.try_wait()? {
            break status;
        }
        if started.elapsed() >= deadline {
            stop(&mut child);
            return Ok(Timing::Stopped { after: stop_after });
        }
        std::thread::sleep(Duration::from_millis(50));
    };
    let read =
        |path: &Path| std::fs::read(path).map(|bytes| String::from_utf8_lossy(&bytes).into_owned());
    if !status.success() {
        return Ok(Timing::Failed {
            reason: last_line(&read(&stderr_path)?),
        });
    }
    Ok(
        parse_bench(&read(&stdout_path)?).unwrap_or_else(|why| Timing::Failed {
            reason: format!("{why:#}"),
        }),
    )
}

/// Stop a timed compile and everything it started.
pub(crate) fn stop(child: &mut Child) {
    #[cfg(unix)]
    {
        let _ = Command::new("kill")
            .args(["-KILL", "--", &format!("-{}", child.id())])
            .stderr(Stdio::null())
            .status();
    }
    let _ = child.kill();
    let _ = child.wait();
}

/// Front-end and build seconds from `rumoca sim bench --json`.
fn parse_bench(stdout: &str) -> Result<Timing> {
    let report: serde_json::Value =
        serde_json::from_str(stdout.trim()).context("parse `rumoca sim bench --json` output")?;
    let field = |name: &str| {
        report[name]
            .as_f64()
            .with_context(|| format!("`rumoca sim bench --json` has no number `{name}`"))
    };
    Ok(Timing::Timed {
        front_end: field("compile_seconds")?,
        build: field("prepare_seconds")?,
    })
}

pub(crate) fn last_line(text: &str) -> String {
    text.lines()
        .map(str::trim)
        .rfind(|line| !line.is_empty())
        .unwrap_or("no diagnostic")
        .to_string()
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::BTreeMap;

    #[test]
    fn the_listing_is_one_model_per_nonempty_line() {
        assert_eq!(
            parse_model_list("Rumoca.A\n\n  Rumoca.B.C  \n"),
            vec!["Rumoca.A".to_string(), "Rumoca.B.C".to_string()]
        );
    }

    #[test]
    fn source_to_first_step_is_front_end_plus_build() {
        let timing =
            parse_bench(r#"{"model":"M","compile_seconds":2.5,"prepare_seconds":8.0}"#).unwrap();
        assert_eq!(
            timing,
            Timing::Timed {
                front_end: 2.5,
                build: 8.0
            }
        );
        assert_eq!(timing.seconds(), Some(10.5));
        assert!(parse_bench(r#"{"compile_seconds":2.5}"#).is_err());
    }

    fn table() -> CompileCeilings {
        CompileCeilings {
            line_seconds: 10.0,
            regression_factor: 1.5,
            removable_fraction: 0.5,
            models: [("Rumoca.Listed".to_string(), 20.0)].into_iter().collect(),
            cannot_finish: BTreeMap::new(),
        }
    }

    fn row(model: &str, timing: Timing) -> Row {
        Row {
            model: model.to_string(),
            timing,
        }
    }

    #[test]
    fn a_stopped_model_fails_and_a_failed_one_has_no_verdict() {
        let rows = [
            row(
                "Rumoca.Fast",
                Timing::Timed {
                    front_end: 1.0,
                    build: 2.0,
                },
            ),
            row(
                "Rumoca.Slow",
                Timing::Timed {
                    front_end: 4.0,
                    build: 6.5,
                },
            ),
            row("Rumoca.Stuck", Timing::Stopped { after: 30.0 }),
            row(
                "Rumoca.Refused",
                Timing::Failed {
                    reason: "ED019".to_string(),
                },
            ),
            row(
                "Rumoca.Listed",
                Timing::Timed {
                    front_end: 5.0,
                    build: 20.0,
                },
            ),
        ];
        let observations = observations(&rows);
        assert_eq!(observations.len(), 4, "a model that failed is not judged");
        let outcome = table().judge(&observations);
        assert_eq!(outcome.failures.len(), 2, "{:?}", outcome.failures);
        assert!(outcome.failures[0].starts_with("Rumoca.Slow:"));
        assert!(outcome.failures[1].starts_with("Rumoca.Stuck:"));
        assert!(
            outcome.inconclusive.is_empty(),
            "raw seconds are always judged"
        );
    }

    #[test]
    fn a_model_is_stopped_at_its_limit_on_the_slowest_trusted_runner() {
        let table = table();
        assert_eq!(table.limit("Rumoca.Unlisted") * SPEED_BOUNDS.1, 30.0);
        assert_eq!(table.limit("Rumoca.Listed") * SPEED_BOUNDS.1, 90.0);
    }

    #[test]
    fn a_table_entry_for_a_library_model_that_is_gone_fails() {
        let table = CompileCeilings {
            models: [
                ("Rumoca.Listed".to_string(), 20.0),
                ("Rumoca.Gone".to_string(), 20.0),
                ("Modelica.Blocks.Slow".to_string(), 20.0),
            ]
            .into_iter()
            .collect(),
            ..table()
        };
        let stale = stale_entries(&table, &["Rumoca.Listed".to_string()]);
        assert_eq!(stale.len(), 1, "{stale:?}");
        assert!(stale[0].starts_with("Rumoca.Gone: listed in"), "{stale:?}");
    }

    /// A stand-in `rumoca`: it lists its models and answers `sim bench` for
    /// each the way a fast, a slow, a stuck, a refused, a loud and a garbled
    /// model would. The stuck one starts a child of its own and records it.
    #[cfg(unix)]
    fn stub_rumoca(dir: &Path) -> PathBuf {
        use std::os::unix::fs::PermissionsExt;
        let path = dir.join("rumoca");
        std::fs::write(
            &path,
            r#"#!/bin/sh
if [ "$1" = compile ]; then
  printf 'Rumoca.Fast\nRumoca.Slow\n\nRumoca.Stuck\nRumoca.Refused\nRumoca.Loud\nRumoca.Garbled\n'
  exit 0
fi
while [ "$1" != --model ]; do shift; done
case "$2" in
  Rumoca.Fast) echo '{"compile_seconds":0.1,"prepare_seconds":0.2}' ;;
  Rumoca.Slow) echo '{"compile_seconds":0.5,"prepare_seconds":0.5}' ;;
  Rumoca.Stuck) sleep 30 & echo $! > "$0.stuck"; wait ;;
  Rumoca.Loud) head -c 262144 /dev/zero | tr '\0' x >&2; echo '{"compile_seconds":0.1,"prepare_seconds":0.1}' ;;
  Rumoca.Garbled) echo 'not json' ;;
  *) echo 'error[ED019]: refused' >&2; exit 1 ;;
esac
"#,
        )
        .unwrap();
        std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
        path
    }

    #[cfg(unix)]
    #[test]
    fn the_library_step_times_stops_and_judges_every_listed_model() {
        let dir = tempfile::tempdir().unwrap();
        let table = dir.path().join(COMPILE_CEILINGS_FILE_REL);
        std::fs::create_dir_all(table.parent().unwrap()).unwrap();
        std::fs::write(
            &table,
            r#"{"line_seconds": 0.5, "regression_factor": 1.5, "removable_fraction": 0.5, "models": {"Rumoca.Gone": 0.6}}"#,
        )
        .unwrap();
        let report = dir.path().join("report.json");
        let args = |report_only| LibraryCompileTimesArgs {
            rumoca: stub_rumoca(dir.path()),
            msl: dir.path().join("msl"),
            report: Some(report.clone()),
            report_only,
            filter: None,
        };

        let started = Instant::now();
        let error = run(args(false), dir.path())
            .expect_err("two models are over the line and one entry is stale");
        assert!(
            started.elapsed() < Duration::from_secs(10),
            "the stuck model is stopped at 1.5 s, not left to run"
        );
        assert!(
            error
                .to_string()
                .starts_with("3 Rumoca library compile-time checks"),
            "{error}"
        );
        let rows: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(&report).unwrap()).unwrap();
        let outcome = |model: &str| {
            rows.as_array()
                .unwrap()
                .iter()
                .find(|row| row["model"] == model)
                .unwrap_or_else(|| panic!("{model} is in the report"))["outcome"]
                .clone()
        };
        assert_eq!(outcome("Rumoca.Fast"), "timed");
        assert_eq!(outcome("Rumoca.Slow"), "timed");
        assert_eq!(outcome("Rumoca.Stuck"), "stopped");
        assert_eq!(outcome("Rumoca.Refused"), "failed");
        assert_eq!(
            outcome("Rumoca.Loud"),
            "timed",
            "a full stderr pipe must not stall it"
        );
        assert_eq!(
            outcome("Rumoca.Garbled"),
            "failed",
            "unreadable output is one model's failure"
        );
        assert_eq!(rows[0]["model"], "Rumoca.Stuck", "slowest first");
        let stuck_child = std::fs::read_to_string(dir.path().join("rumoca.stuck")).unwrap();
        let alive = || Path::new(&format!("/proc/{}", stuck_child.trim())).exists();
        let stopping = Instant::now();
        while alive() && stopping.elapsed() < Duration::from_secs(5) {
            std::thread::sleep(Duration::from_millis(20));
        }
        assert!(!alive(), "stopping a model also stops what it started");

        run(args(true), dir.path()).expect("a report-only run records without failing");
        let filtered = LibraryCompileTimesArgs {
            filter: Some("Nothing".to_string()),
            ..args(true)
        };
        assert!(
            run(filtered, dir.path()).is_err(),
            "no model to time is an error"
        );
    }
}
