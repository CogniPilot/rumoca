//! The gate on per-model transitions (`rumoca_msl_quality::judge`).
//!
//! When the baseline records `model_states`, a run is judged model by model
//! against it, with the rule the promotion ratchet uses: a model worse than its
//! own baseline state fails (unless a crossed boundary reviews the change), a
//! model that must be re-measured (a watchdog kill, a failed OMC reference)
//! fails until it is, and every model whose mean channel error rose is listed
//! and must be stated exactly by the generated `msl_accuracy_changes.json`
//! keyed to the baseline's sha256, so the PR that trades accuracy carries the
//! reviewed list promotion checks. This replaces the stage-count, aggregate
//! trace and certified-cohort reasons; the soundness, tensor, runtime, roster
//! and exception-file checks still apply.

use super::*;
use rumoca_msl_quality::snapshot::{
    crossed_links, has_old_side, judge_snapshot_with_certification_detail,
};
use rumoca_msl_quality::{
    ACCURACY_STATEMENT_FILE, ModelStates, PerModelVerdict, ReviewedChanges, sha256_hex,
    stale_stage_drops, statement_baseline_key,
};

/// The checked-in accuracy statement this run reads: one path for the judge
/// and the snapshot writer, so they never read different files.
fn accuracy_statement_path() -> PathBuf {
    msl_workspace_root().join(ACCURACY_STATEMENT_FILE)
}

/// The accuracy statement at `path`, or `None` when there is no file.
fn read_accuracy_statement(path: &Path) -> io::Result<Option<Vec<u8>>> {
    match fs::read(path) {
        Ok(bytes) => Ok(Some(bytes)),
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(None),
        Err(error) => Err(error),
    }
}

/// The key of the accuracy statement in this run's tree, as the snapshot
/// records it in `ABSORBED_STATEMENT_FIELD`: a baseline promoted from the
/// snapshot then names the statement it absorbed.
pub(super) fn absorbed_statement_key() -> io::Result<serde_json::Value> {
    let statement = read_accuracy_statement(&accuracy_statement_path())?;
    let key = statement_baseline_key(statement.as_deref()).map_err(io::Error::other)?;
    Ok(key.map_or(serde_json::Value::Null, serde_json::Value::String))
}

fn read_json(path: &Path, what: &str) -> io::Result<(Vec<u8>, serde_json::Value)> {
    let bytes = fs::read(path)?;
    let value = serde_json::from_slice(&bytes)
        .map_err(|error| io::Error::other(format!("invalid {what} {}: {error}", path.display())))?;
    Ok((bytes, value))
}

/// Judge the current snapshot per model against the raw promoted asset (the
/// baseline promotion judges against), or, offline, against the gate's own
/// baseline. `None` when the run predates `model_states`, or when the baseline
/// predates them and no crossed boundary pins evidence (then the aggregate rule
/// applies).
pub(super) fn per_model_verdict(gate_baseline: &Path) -> io::Result<Option<PerModelVerdict>> {
    let baseline = promoted_baseline_file().unwrap_or_else(|| {
        println!(
            "MSL per-model: no promoted baseline asset; judging against {} (local/offline only)",
            gate_baseline.display()
        );
        gate_baseline.to_path_buf()
    });
    per_model_verdict_at(
        &baseline,
        &msl_quality_current_path(),
        &accuracy_statement_path(),
        &msl_workspace_root(),
        PhaseBudgets::configured().map_err(io::Error::other)?,
    )
}

/// The per-model verdict of the snapshot at `current_path` against the
/// baseline at `baseline_path`. `budgets` are the run's phase budgets: the
/// caller states them, so the verdict depends on its arguments alone and not
/// on the parity configuration a run left in the MSL cache.
pub(super) fn per_model_verdict_at(
    baseline_path: &Path,
    current_path: &Path,
    statement_path: &Path,
    evidence_root: &Path,
    budgets: PhaseBudgets,
) -> io::Result<Option<PerModelVerdict>> {
    let (baseline_bytes, baseline) = read_json(baseline_path, "quality baseline")?;
    let (_, current) = read_json(current_path, "quality snapshot")?;
    let crossed = crossed_links(&current, &baseline).map_err(io::Error::other)?;
    if !has_old_side(&baseline, &crossed) {
        return Ok(None);
    }
    if current.get("model_states").is_none() {
        return Err(io::Error::other(format!(
            "{} records no model_states, but the baseline side does",
            current_path.display()
        )));
    }
    let statement = read_accuracy_statement(statement_path)?;
    let mut verdict = judge_snapshot_with_certification_detail(
        &current,
        &baseline,
        &sha256_hex(&baseline_bytes),
        &crossed,
        statement.as_deref(),
        evidence_root,
        |model| certification_timing_detail(&current, model),
    )
    .map_err(io::Error::other)?;
    if let Some(verdict) = verdict.as_mut() {
        // A reviewed stage drop whose model now completes well inside its
        // budget has outlived its reason: refuse it until the entry is deleted.
        let reviewed = ReviewedChanges::load(&crossed, evidence_root).map_err(io::Error::other)?;
        let states: ModelStates = serde_json::from_value(current["model_states"].clone())
            .map_err(|error| io::Error::other(format!("model_states: {error}")))?;
        verdict.regressions.extend(stale_stage_drops(
            &reviewed,
            &states,
            budgets.simulation_seconds(),
            CERTIFICATION_TIMING_MARGIN,
        ));
    }
    Ok(verdict)
}

fn certification_timing_detail(current: &serde_json::Value, model: &str) -> Option<String> {
    let timing: TimingMarginEntry =
        serde_json::from_value(current.get("timing_margin_models")?.get(model)?.clone()).ok()?;
    let speed = timing.speed?;
    (timing.inconclusive.is_none() && timing.budget_share > CERTIFICATION_TIMING_MARGIN).then(|| {
        let phase = if timing.phase == "Sim" { "Simulation" } else { &timing.phase };
        format!(
            "{phase} exceeded the certification timing margin (normalized budget share {:.6}, allowed at most {CERTIFICATION_TIMING_MARGIN:.2}, runner speed {speed:.6})",
            timing.budget_share
        )
    })
}

/// The gate's failure under the per-model rule, after the parity and context
/// checks every run must pass, and with the checks transitions do not replace.
pub(super) fn per_model_gate_failure_reasons(
    gate_input: MslQualityGateInput<'_>,
    baseline: &MslQualityBaseline,
    measurement: &MslParityMeasurement,
    verdict: &PerModelVerdict,
) -> Vec<String> {
    if let Some(reason) = measurement.gate_failure_reason() {
        return vec![reason];
    }
    let parity_input = measurement.gate_input();
    if let Some(reason) = msl_quality_context_mismatch_reason(gate_input, baseline, parity_input) {
        return vec![format!(
            "MSL quality baseline context mismatch: {reason}. Update {} only with explicit review approval",
            MSL_QUALITY_BASELINE_FILE_REL
        )];
    }
    for line in verdict.report.iter().chain(&verdict.improvements) {
        println!("MSL per-model: {line}");
    }
    let mut reasons = verdict.regressions.clone();
    reasons.extend(
        verdict
            .inconclusive
            .iter()
            .map(|line| format!("{line} (re-measure first)")),
    );
    push_tensor_preservation_regression_reasons(&mut reasons, gate_input, baseline);
    push_trace_soundness_reasons(&mut reasons, gate_input, baseline, parity_input);
    push_runtime_ratio_regression_reasons(&mut reasons, baseline, parity_input);
    reasons
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_msl_quality::{BandLabel, ModelStage, ModelState, StageSeconds, TraceState};
    use serde_json::json;

    /// The ranking floor is stated in `rumoca-msl-quality`, which depends on
    /// no workspace crate, as 1% of the mean channel error a high-agreement
    /// model may have. This is where both are visible.
    #[test]
    fn the_ranking_floor_is_one_percent_of_the_high_agreement_mean() {
        assert_eq!(
            rumoca_msl_quality::ranking::RANKING_FLOOR,
            rumoca_sim::sim_trace_compare::HIGH_AGREEMENT_MEAN_CHANNEL_THRESHOLD / 100.0
        );
    }

    fn simulated(error: f64) -> serde_json::Value {
        serde_json::to_value(ModelState {
            stage: ModelStage::Simulated,
            outcome: None,
            trace: TraceState::Scored(BandLabel::High),
            compared_channels: 3,
            trace_violation_mass: Some(0.0),
            mean_channel_bounded_l1: Some(error),
            certified: false,
            certified_at: None,
            ranked_mean_channel_bounded_l1: None,
            ranked_trace_violation_mass: None,
            roster: false,
            stage_seconds: StageSeconds::default(),
        })
        .unwrap()
    }

    struct Files(PathBuf);

    impl Files {
        fn new(name: &str) -> Self {
            let dir = std::env::temp_dir()
                .join(format!("msl-per-model-gate-{name}-{}", std::process::id()));
            fs::create_dir_all(&dir).unwrap();
            Self(dir)
        }

        fn write(&self, file: &str, value: &serde_json::Value) -> PathBuf {
            let path = self.0.join(file);
            fs::write(&path, serde_json::to_vec_pretty(value).unwrap()).unwrap();
            path
        }

        /// The verdict under the CI budgets (20 s attempt, 45 s simulation).
        fn verdict(&self) -> io::Result<Option<PerModelVerdict>> {
            self.verdict_with_sim_budget(45.0)
        }

        fn verdict_with_sim_budget(&self, seconds: f64) -> io::Result<Option<PerModelVerdict>> {
            per_model_verdict_at(
                &self.0.join("baseline.json"),
                &self.0.join("current.json"),
                &self.0.join("msl_accuracy_changes.json"),
                &self.0,
                PhaseBudgets::new(20.0, seconds).expect("valid budgets"),
            )
        }
    }

    impl Drop for Files {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }

    fn snapshot(states: Option<serde_json::Value>) -> serde_json::Value {
        let mut snapshot = json!({ "quality_gate_version": 15, "omc_version": "OMC 1.27" });
        if let Some(states) = states {
            snapshot["model_states"] = states;
        }
        snapshot
    }

    #[test]
    fn a_baseline_without_states_keeps_the_aggregate_rule() {
        let files = Files::new("aggregate");
        files.write("baseline.json", &snapshot(None));
        files.write(
            "current.json",
            &snapshot(Some(json!({ "A": simulated(1.0) }))),
        );
        assert_eq!(files.verdict().unwrap(), None);
    }

    #[test]
    fn a_run_without_states_against_a_baseline_with_them_is_refused() {
        let files = Files::new("refused");
        files.write(
            "baseline.json",
            &snapshot(Some(json!({ "A": simulated(1.0) }))),
        );
        files.write("current.json", &snapshot(None));
        let error = files.verdict().unwrap_err().to_string();
        assert!(error.contains("records no model_states"), "{error}");
    }

    #[test]
    fn an_uncertified_model_reports_the_measured_phase_and_margin() {
        let files = Files::new("timing-detail");
        let mut before = snapshot(Some(json!({ "SMEE_Rectifier": simulated(1.0e-5) })));
        before["model_states"]["SMEE_Rectifier"]["certified"] = json!(true);
        before["model_states"]["SMEE_Rectifier"]["stage_seconds"]["speed"] = json!(1.0);
        before["model_states"]["SMEE_Rectifier"]["certified_at"] = json!(1.0);
        let mut current = before.clone();
        current["model_states"]["SMEE_Rectifier"]["certified"] = json!(false);
        current["timing_margin_models"] = json!({
            "SMEE_Rectifier": {"phase": "Sim", "budget_share": 0.527685, "speed": 1.0}
        });
        files.write("baseline.json", &before);
        files.write("current.json", &current);
        let reasons = files.verdict().unwrap().unwrap().regressions;
        assert_eq!(
            reasons,
            [
                "SMEE_Rectifier: Simulation exceeded the certification timing margin (normalized budget share 0.527685, allowed at most 0.50, runner speed 1.000000)"
            ]
        );
    }

    #[test]
    fn the_gate_rules_on_the_statement_keyed_to_its_baseline() {
        let files = Files::new("statement");
        let baseline = files.write(
            "baseline.json",
            &snapshot(Some(json!({ "A": simulated(1.0e-3) }))),
        );
        files.write(
            "current.json",
            &snapshot(Some(json!({ "A": simulated(2.0e-3) }))),
        );
        // Unstated: the rise fails the PR, not main's promotion after merge.
        let unstated = files.verdict().unwrap().unwrap();
        assert_eq!(unstated.regressions.len(), 1, "{:?}", unstated.regressions);
        assert!(unstated.regressions[0].contains("mean channel error rose"));
        let statement = |key: &str| {
            json!({
                "schema_version": 1,
                "baseline_sha256": key,
                "rose": [{ "model": "A", "before": 1.0e-3, "after": 2.0e-3 }],
            })
        };
        let key = sha256_hex(&fs::read(&baseline).unwrap());
        files.write("msl_accuracy_changes.json", &statement(&key));
        let stated = files.verdict().unwrap().unwrap();
        assert!(stated.regressions.is_empty(), "{:?}", stated.regressions);
        // Keyed to another baseline: refused as stale.
        files.write("msl_accuracy_changes.json", &statement(&"0".repeat(64)));
        let error = files.verdict().unwrap_err().to_string();
        assert!(error.starts_with("stale accuracy statement"), "{error}");
    }

    /// After main promotes the snapshot of a run that carried a statement, the
    /// promoted baseline names that statement as absorbed: the same tree still
    /// passes against it (no stale refusal), a new rise against it still has
    /// to be stated, and a row the baseline contradicts is refused.
    #[test]
    fn a_statement_the_promoted_baseline_absorbed_does_not_stale_the_gate() {
        let files = Files::new("absorbed");
        let old_key = "e".repeat(64);
        let statement = json!({
            "schema_version": 1,
            "baseline_sha256": old_key,
            "rose": [{ "model": "A", "before": 1.0e-3, "after": 2.0e-3 }],
        });
        files.write("msl_accuracy_changes.json", &statement);
        let promoted = |error: f64| {
            let mut baseline = snapshot(Some(json!({ "A": simulated(error) })));
            baseline[rumoca_msl_quality::ABSORBED_STATEMENT_FIELD] = json!(old_key);
            baseline
        };
        files.write("baseline.json", &promoted(2.0e-3));
        // The promoting run's own values again: passes, nothing stated.
        files.write(
            "current.json",
            &snapshot(Some(json!({ "A": simulated(2.0e-3) }))),
        );
        let same = files.verdict().unwrap().unwrap();
        assert!(same.regressions.is_empty(), "{:?}", same.regressions);
        // A new rise against the promoted baseline is unstated, so refused.
        files.write(
            "current.json",
            &snapshot(Some(json!({ "A": simulated(3.0e-3) }))),
        );
        let risen = files.verdict().unwrap().unwrap();
        assert_eq!(risen.regressions.len(), 1, "{:?}", risen.regressions);
        assert!(risen.regressions[0].contains("mean channel error rose"));
        // The baseline scoring A worse than the statement's row: refused.
        files.write("baseline.json", &promoted(2.5e-3));
        let error = files.verdict().unwrap_err().to_string();
        assert!(error.contains("disagrees with the baseline"), "{error}");
    }

    #[test]
    fn the_gate_honors_a_crossed_reviewed_removal_only() {
        let files = Files::new("reviewed");
        let mut baseline = snapshot(Some(json!({ "A": simulated(1.0), "Gone": simulated(1.0) })));
        baseline["quality_gate_version"] = json!(14);
        files.write("baseline.json", &baseline);
        let mut current = snapshot(Some(json!({ "A": simulated(1.0) })));
        current["reference_boundary_migration"] = json!({
            "from_quality_gate_version": 14,
            "to_quality_gate_version": 15,
            "reviewed_changes": { "removed_targets": ["Gone"] },
        });
        files.write("current.json", &current);
        let reviewed = files.verdict().unwrap().unwrap();
        assert!(
            reviewed.regressions.is_empty(),
            "{:?}",
            reviewed.regressions
        );
        // The same link, already behind the baseline, is not crossed.
        baseline["quality_gate_version"] = json!(15);
        files.write("baseline.json", &baseline);
        let behind = files.verdict().unwrap().unwrap();
        assert_eq!(
            behind.regressions,
            vec!["Gone: left the sim targets without a reviewed removal".to_string()]
        );
    }

    /// The standing list of reviewed stage drops applies with nothing crossed
    /// (a promoted baseline of the run's own version): a final Sim kill of a
    /// listed model passes, the same kill unlisted fails, and an entry whose
    /// model now runs well inside its budget is refused until it is deleted.
    #[test]
    fn the_standing_stage_drop_list_applies_at_the_same_version_and_goes_stale() {
        use rumoca_msl_quality::stage_drops::REVIEWED_STAGE_DROPS_FILE;
        use rumoca_msl_quality::{Remeasurement, UnscoredCause};
        let files = Files::new("standing-drops");
        files.write(
            "baseline.json",
            &snapshot(Some(json!({ "M": simulated(1.0e-3) }))),
        );
        let killed = ModelState {
            stage: ModelStage::Initialized,
            outcome: Some("sim_timeout".to_string()),
            trace: TraceState::Unscored(UnscoredCause::NotSimulated),
            compared_channels: 0,
            trace_violation_mass: None,
            mean_channel_bounded_l1: None,
            certified: false,
            certified_at: None,
            ranked_mean_channel_bounded_l1: None,
            ranked_trace_violation_mass: None,
            roster: false,
            stage_seconds: StageSeconds {
                timeout_phase: Some("Sim".to_string()),
                remeasured: Some(Remeasurement {
                    stage: "Sim".to_string(),
                    factor: 3.0,
                    speed: Some(1.0),
                    control: None,
                    control_missing: None,
                }),
                speed: Some(1.0),
                ..StageSeconds::default()
            },
        };
        files.write(
            "current.json",
            &snapshot(Some(json!({ "M": killed.clone() }))),
        );
        let unlisted = files.verdict().unwrap().unwrap();
        assert_eq!(unlisted.regressions.len(), 1, "{:?}", unlisted.regressions);
        let list = files.0.join(REVIEWED_STAGE_DROPS_FILE);
        fs::create_dir_all(list.parent().unwrap()).unwrap();
        fs::write(
            &list,
            r##"{ "schema_version": 1, "stage_drops": { "M": { "phase": "Sim", "cause": "#1" } } }"##,
        )
        .unwrap();
        let listed = files.verdict().unwrap().unwrap();
        assert!(listed.regressions.is_empty(), "{:?}", listed.regressions);
        // Fixed: M simulates in 9 s of its 45 s budget, so the entry is stale.
        let mut fast = simulated(1.0e-3);
        fast["stage_seconds"] = json!({ "run": 9.0, "speed": 1.0 });
        files.write("current.json", &snapshot(Some(json!({ "M": fast }))));
        let stale = files.verdict().unwrap().unwrap();
        assert_eq!(stale.regressions.len(), 1, "{:?}", stale.regressions);
        assert!(stale.regressions[0].contains("delete the entry"));
        // The budget is the caller's, not the parity configuration's: under
        // the 12 s of a filtered run, 9 s is not well inside it, and the entry
        // is not stale.
        let short = files.verdict_with_sim_budget(12.0).unwrap().unwrap();
        assert!(short.regressions.is_empty(), "{:?}", short.regressions);
        // An entry whose outcome depends on the runner's CPU class: the same
        // fast run does not make it stale, and the kill is still accepted.
        fs::write(
            &list,
            r##"{ "schema_version": 1, "stage_drops": {
                "M": { "phase": "Sim", "cause": "#1", "runner_class": true } } }"##,
        )
        .unwrap();
        let on_the_fast_class = files.verdict().unwrap().unwrap();
        assert!(
            on_the_fast_class.regressions.is_empty(),
            "{:?}",
            on_the_fast_class.regressions
        );
        files.write("current.json", &snapshot(Some(json!({ "M": killed }))));
        let on_the_slow_class = files.verdict().unwrap().unwrap();
        assert!(
            on_the_slow_class.regressions.is_empty(),
            "{:?}",
            on_the_slow_class.regressions
        );
    }

    #[test]
    fn a_runner_class_entry_excuses_nothing_but_a_final_sim_kill() {
        use rumoca_msl_quality::stage_drops::REVIEWED_STAGE_DROPS_FILE;
        use rumoca_msl_quality::{CompilePhase, Remeasurement, UnscoredCause};
        let files = Files::new("runner-class-scope");
        files.write(
            "baseline.json",
            &snapshot(Some(json!({ "M": simulated(1.0e-3) }))),
        );
        let list = files.0.join(REVIEWED_STAGE_DROPS_FILE);
        fs::create_dir_all(list.parent().unwrap()).unwrap();
        fs::write(
            &list,
            r##"{ "schema_version": 1, "stage_drops": {
                "M": { "phase": "Sim", "cause": "#1", "runner_class": true } } }"##,
        )
        .unwrap();
        let dropped = |stage: ModelStage, outcome: &str, killed_in: Option<&str>| ModelState {
            stage,
            outcome: Some(outcome.to_string()),
            trace: TraceState::Unscored(UnscoredCause::NotSimulated),
            compared_channels: 0,
            trace_violation_mass: None,
            mean_channel_bounded_l1: None,
            certified: false,
            certified_at: None,
            ranked_mean_channel_bounded_l1: None,
            ranked_trace_violation_mass: None,
            roster: false,
            stage_seconds: StageSeconds {
                timeout_phase: killed_in.map(str::to_string),
                remeasured: killed_in.map(|stage| Remeasurement {
                    stage: stage.to_string(),
                    factor: 3.0,
                    speed: Some(1.0),
                    control: None,
                    control_missing: None,
                }),
                speed: Some(1.0),
                ..StageSeconds::default()
            },
        };
        let regressions = |state: ModelState| {
            files.write("current.json", &snapshot(Some(json!({ "M": state }))));
            files.verdict().unwrap().unwrap().regressions
        };
        // The entry's own case: a final kill in the Sim stage.
        let sim_kill = dropped(ModelStage::Initialized, "sim_timeout", Some("Sim"));
        assert!(regressions(sim_kill).is_empty());
        // A final kill of the same model in another stage is a regression.
        let ic_kill = dropped(ModelStage::Compiled, "ic_timeout", Some("IC"));
        assert_eq!(regressions(ic_kill).len(), 1);
        // So is a compile failure, which no watchdog killed.
        let compile_failure = dropped(
            ModelStage::FailedAt(CompilePhase::Flatten),
            "flatten_error",
            None,
        );
        assert_eq!(regressions(compile_failure).len(), 1);
    }

    #[test]
    fn the_first_crossing_judges_against_the_evidence_its_boundary_pins() {
        let files = Files::new("evidence");
        let evidence = json!({
            "schema_version": 1,
            "source_run": "ci-1",
            "source_commit": "abc",
            "caveats": [],
            "model_states": { "A": simulated(1.0), "B": simulated(1.0) },
        });
        let evidence_path = files.write("evidence.json", &evidence);
        let sha = sha256_hex(&fs::read(&evidence_path).unwrap());
        let mut baseline = snapshot(None);
        baseline["quality_gate_version"] = json!(14);
        files.write("baseline.json", &baseline);
        let mut current = snapshot(Some(json!({ "A": simulated(1.0) })));
        current["reference_boundary_migration"] = json!({
            "from_quality_gate_version": 14,
            "to_quality_gate_version": 15,
            "evidence_model_states": { "file": "evidence.json", "sha256": sha },
        });
        files.write("current.json", &current);
        // B is in the evidence and gone from the run: judged, and refused.
        let verdict = files.verdict().unwrap().unwrap();
        assert_eq!(
            verdict.regressions,
            vec!["B: left the sim targets without a reviewed removal".to_string()]
        );
    }
}
