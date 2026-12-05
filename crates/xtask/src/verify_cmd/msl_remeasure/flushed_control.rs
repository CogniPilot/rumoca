//! The flushed control of a re-measured Sim stage (rule B's class term,
//! `rumoca_msl_quality::class_cost`).
//!
//! On a shard whose runner charges for subnormal arithmetic, a Sim stage the
//! re-measure completed is timed once more, by a focused `verify msl-parity
//! --flush-subnormals-timing-only` into a directory of its own: the same model,
//! the same raised budget, with subnormals flushed in the simulation run, and
//! no trace. Its step count and Sim time are recorded with the
//! re-measurement; its row never replaces the shard's.

use super::*;
use rumoca_msl_quality::class_cost::{FlushedControl, RunnerClass};

/// The shard's runner class, from its own results' timings.
pub(super) fn shard_runner(results: &Value) -> Option<RunnerClass> {
    let timings = results.get("timings")?;
    Some(RunnerClass {
        cpu: timings.get("runner_cpu")?.as_str()?.to_string(),
        r_s: timings.get("subnormal_multiply_ratio")?.as_f64()?,
    })
}

/// Whether a re-measured stage gets a flushed control: a Sim stage that
/// completed on a runner that charges for subnormal arithmetic.
pub(super) fn wants_control(stage: &str, row: &Value, runner: Option<&RunnerClass>) -> bool {
    stage == "Sim"
        && row.get("sim_status").and_then(Value::as_str) == Some("sim_ok")
        && runner.is_some_and(RunnerClass::charges)
}

/// Time `model` once more into `dir`, with subnormals flushed in its
/// simulation run and its Sim budget raised by `factor`: its step count and
/// Sim time, or why there are none.
pub(super) fn flushed_control(
    model: &str,
    factor: f64,
    dir: &Path,
    parity_args: &[String],
    focused_parity: &mut dyn FnMut(&[OsString]) -> Result<String>,
) -> std::result::Result<FlushedControl, String> {
    fs::create_dir_all(dir).map_err(|error| format!("create {}: {error}", dir.display()))?;
    let raised = format!("Sim={factor}");
    let mut focused: Vec<OsString> = vec!["verify".into(), "msl-parity".into()];
    focused.extend(["--results-dir".into(), dir.as_os_str().to_owned()]);
    focused.extend(
        [
            "--sim-match-exact",
            "--sim-match",
            model,
            "--raise-stage",
            raised.as_str(),
            "--flush-subnormals-timing-only",
            "--no-remote-quality-baseline",
            "--allow-unmeasured-parity",
            "--no-omc-reference",
        ]
        .into_iter()
        .map(OsString::from),
    );
    focused.extend(parity_args.iter().map(OsString::from));
    let status = focused_parity(&focused).map_err(|error| format!("run: {error:#}"))?;
    println!("msl-remeasure: {model} flushed control: exit {status}");
    let results = read_json(&dir.join("msl_results.json"))
        .map_err(|error| format!("the flushed control wrote no results: {error:#}"))?;
    let row = results
        .get("model_results")
        .and_then(Value::as_array)
        .and_then(|rows| {
            rows.iter()
                .find(|row| row.get("model_name").and_then(Value::as_str) == Some(model))
        })
        .ok_or_else(|| "the flushed control wrote no row for the model".to_string())?;
    let status = row.get("sim_status").and_then(Value::as_str);
    if status != Some("sim_ok") {
        return Err(format!(
            "the flushed control did not complete its simulation ({})",
            status.unwrap_or("no status")
        ));
    }
    let run_seconds = row.get("sim_run_seconds").and_then(Value::as_f64);
    let steps = row
        .get("sim_settings")
        .and_then(|settings| settings.get("steps"))
        .and_then(Value::as_u64);
    match (steps, run_seconds) {
        (Some(steps), Some(run_seconds)) => Ok(FlushedControl { steps, run_seconds }),
        _ => Err("the flushed control recorded no steps or Sim time".to_string()),
    }
}

/// What a shard's re-measure needs to run flushed controls: its runner class
/// and its arguments.
pub(super) struct Controls<'a> {
    runner: Option<RunnerClass>,
    args: &'a VerifyMslRemeasureArgs,
}

impl<'a> Controls<'a> {
    /// The controls of the shard whose `results` are re-measured.
    pub(super) fn new(results: &Value, args: &'a VerifyMslRemeasureArgs) -> Self {
        Self {
            runner: shard_runner(results),
            args,
        }
    }

    /// `candidate`'s re-measurement (the `index`th) of `row`, with its
    /// flushed control when it wants one: run into a directory of its own
    /// unless the shard's re-measure deadline has passed, and recorded, or
    /// why there is none.
    pub(super) fn remeasurement(
        &self,
        candidate: &Candidate,
        index: usize,
        row: &Value,
        focused_parity: &mut dyn FnMut(&[OsString]) -> Result<String>,
    ) -> Result<Remeasurement> {
        let mut remeasurement = candidate.remeasurement.clone();
        if !wants_control(&remeasurement.stage, row, self.runner.as_ref()) {
            return Ok(remeasurement);
        }
        let now = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .context("read the clock")?
            .as_secs();
        let dir = self
            .args
            .results_dir
            .join("remeasure")
            .join(format!("{index}-flushed"));
        let control = match not_started(0, 1, self.args.stop_starting_after, now) {
            Some(why) => Err(format!("not started: {why}")),
            None => flushed_control(
                &candidate.model,
                remeasurement.factor,
                &dir,
                &self.args.parity_args,
                focused_parity,
            ),
        };
        match control {
            Ok(control) => remeasurement.control = Some(control),
            Err(why) => remeasurement.control_missing = Some(why),
        }
        Ok(remeasurement)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn xeon() -> RunnerClass {
        RunnerClass {
            cpu: "Intel(R) Xeon(R) 6975P-C".to_string(),
            r_s: 245.0,
        }
    }

    #[test]
    fn the_shard_runner_is_read_from_its_own_timings() {
        let results = json!({ "timings": {
            "runner_cpu": "Intel(R) Xeon(R) 6975P-C",
            "subnormal_multiply_ratio": 245.0,
        } });
        assert_eq!(shard_runner(&results), Some(xeon()));
        assert_eq!(
            shard_runner(&json!({ "timings": { "runner_cpu": "x" } })),
            None
        );
    }

    #[test]
    fn only_a_completed_sim_stage_on_a_charging_runner_gets_a_control() {
        let ok = json!({ "sim_status": "sim_ok" });
        let epyc = RunnerClass {
            cpu: "AMD EPYC 7763 64-Core Processor".to_string(),
            r_s: 1.0,
        };
        assert!(wants_control("Sim", &ok, Some(&xeon())));
        assert!(!wants_control("Sim", &ok, Some(&epyc)));
        assert!(!wants_control("Sim", &ok, None));
        assert!(!wants_control("IC", &ok, Some(&xeon())));
        assert!(!wants_control(
            "Sim",
            &json!({ "sim_status": "sim_timeout" }),
            Some(&xeon())
        ));
    }

    fn args(results_dir: &Path, extra: &[&str]) -> VerifyMslRemeasureArgs {
        use clap::Parser;
        #[derive(clap::Parser)]
        struct Cli {
            #[command(flatten)]
            args: VerifyMslRemeasureArgs,
        }
        let dir = results_dir.to_string_lossy().into_owned();
        let argv = ["remeasure", "--results-dir", dir.as_str()]
            .into_iter()
            .chain(extra.iter().copied());
        Cli::try_parse_from(argv).unwrap().args
    }

    fn killed_sim() -> Candidate {
        Candidate {
            model: "Killed".to_string(),
            remeasurement: Remeasurement {
                stage: "Sim".to_string(),
                factor: 3.0,
                speed: Some(1.0),
                control: None,
                control_missing: None,
            },
        }
    }

    fn charging_results() -> Value {
        json!({ "timings": {
            "runner_cpu": "Intel(R) Xeon(R) 6975P-C",
            "subnormal_multiply_ratio": 245.0,
        } })
    }

    /// The shard's re-measurement takes its control only where it wants one,
    /// records why there is none past the deadline, and otherwise records
    /// the flushed run.
    #[test]
    fn a_re_measurement_takes_its_control_only_where_it_wants_one() {
        let shard = tempfile::tempdir().unwrap();
        let ok_row = json!({ "model_name": "Killed", "sim_status": "sim_ok" });
        let calls = std::cell::Cell::new(0);
        let mut focused_parity = |focused: &[OsString]| -> Result<String> {
            calls.set(calls.get() + 1);
            let dir = PathBuf::from(&focused[3]);
            let row = json!({
                "model_name": "Killed",
                "sim_status": "sim_ok",
                "sim_run_seconds": 20.0,
                "sim_settings": { "steps": 67_526 },
            });
            fs::write(
                dir.join("msl_results.json"),
                json!({ "model_results": [row] }).to_string(),
            )?;
            Ok("exit status: 0".to_string())
        };
        // A runner that does not charge: nothing is run.
        let quiet = args(shard.path(), &[]);
        let not_charging = json!({ "timings": { "runner_cpu": "AMD EPYC 7763", "subnormal_multiply_ratio": 1.0 } });
        let measured = Controls::new(&not_charging, &quiet)
            .remeasurement(&killed_sim(), 0, &ok_row, &mut focused_parity)
            .unwrap();
        assert_eq!(measured, killed_sim().remeasurement);
        // Past the shard's deadline: no run, and the reason is recorded.
        let late = args(shard.path(), &["--stop-starting-after", "0"]);
        let measured = Controls::new(&charging_results(), &late)
            .remeasurement(&killed_sim(), 1, &ok_row, &mut focused_parity)
            .unwrap();
        assert!(
            measured.control_missing.as_deref().is_some_and(
                |why| why.starts_with("not started: past the shard's re-measure deadline")
            ),
            "{measured:?}"
        );
        assert_eq!(calls.get(), 0);
        // Otherwise the flushed run is taken and recorded.
        let on_time = args(shard.path(), &[]);
        let measured = Controls::new(&charging_results(), &on_time)
            .remeasurement(&killed_sim(), 2, &ok_row, &mut focused_parity)
            .unwrap();
        assert_eq!(calls.get(), 1);
        assert_eq!(
            measured.control,
            Some(FlushedControl {
                steps: 67_526,
                run_seconds: 20.0
            })
        );
        assert!(shard.path().join("remeasure/2-flushed").is_dir());
    }

    /// The control runs the model alone, flushed and timing-only, at the
    /// re-measure's raised budget, and takes its steps and Sim time.
    #[test]
    fn a_flushed_control_runs_the_model_alone_and_takes_its_steps_and_time() {
        let shard = tempfile::tempdir().unwrap();
        let dir = shard.path().join("remeasure/0-flushed");
        let mut seen = Vec::new();
        let written = dir.clone();
        let mut focused_parity = |focused: &[OsString]| -> Result<String> {
            seen = focused.to_vec();
            let row = json!({
                "model_name": "Killed",
                "sim_status": "sim_ok",
                "sim_run_seconds": 20.0,
                "sim_settings": { "steps": 67_526 },
            });
            fs::write(
                written.join("msl_results.json"),
                json!({ "model_results": [row] }).to_string(),
            )?;
            Ok("exit status: 0".to_string())
        };
        let control = flushed_control("Killed", 3.0, &dir, &[], &mut focused_parity).unwrap();
        assert_eq!(
            control,
            FlushedControl {
                steps: 67_526,
                run_seconds: 20.0
            }
        );
        let seen = seen
            .iter()
            .map(|arg| arg.to_string_lossy().into_owned())
            .collect::<Vec<_>>();
        assert_eq!(seen[3], dir.to_string_lossy());
        assert_eq!(
            seen[4..],
            [
                "--sim-match-exact",
                "--sim-match",
                "Killed",
                "--raise-stage",
                "Sim=3",
                "--flush-subnormals-timing-only",
                "--no-remote-quality-baseline",
                "--allow-unmeasured-parity",
                "--no-omc-reference",
            ]
        );
    }

    /// A control that did not complete, or recorded no steps, says why.
    #[test]
    fn a_control_that_did_not_complete_says_why() {
        for (row, why) in [
            (
                json!({ "model_name": "Killed", "sim_status": "sim_timeout" }),
                "did not complete its simulation (sim_timeout)",
            ),
            (
                json!({ "model_name": "Killed", "sim_status": "sim_ok", "sim_run_seconds": 20.0 }),
                "recorded no steps or Sim time",
            ),
            (
                json!({ "model_name": "Other" }),
                "wrote no row for the model",
            ),
        ] {
            let shard = tempfile::tempdir().unwrap();
            let dir = shard.path().join("flushed");
            let written = dir.clone();
            let mut focused_parity = |_: &[OsString]| -> Result<String> {
                fs::write(
                    written.join("msl_results.json"),
                    json!({ "model_results": [row.clone()] }).to_string(),
                )?;
                Ok("exit status: 0".to_string())
            };
            let error = flushed_control("Killed", 3.0, &dir, &[], &mut focused_parity).unwrap_err();
            assert!(error.contains(why), "{error}");
        }
    }
}
