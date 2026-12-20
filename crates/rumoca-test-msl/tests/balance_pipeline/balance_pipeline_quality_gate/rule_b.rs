//! Rule B: certification timing normalized by the shard's runner speed
//! (`rumoca_msl_quality::speed`).
//!
//! Every shard OMC-times the same pinned calibration set, so its speed `k` is
//! measured against one common frame: the calibration references the baseline
//! stores, fixed when the frame was set. A strict-high model is certified when
//! its worst phase share, every phase time divided by its shard's `k`, fits the
//! margin, so a slow runner neither uncertifies a model nor lets a fast one
//! certify a near-budget model on luck. When the gauge cannot be trusted the
//! model is not certified and its state says why (naming the shard, the reason
//! and the fix): a transition from certified is then inconclusive, never a
//! judgement on absolute time. A baseline without references sets the frame
//! from this run: each calibration model's median over the shards, so the
//! frame is the run's median runner, and certification and the stored
//! references share it.

use super::*;
use rumoca_msl_quality::class_cost::SimVerdict;
use rumoca_msl_quality::snapshot::carried_states;
use rumoca_msl_quality::speed::{SpeedGauge, calibration_timings, frame_references};
use rumoca_msl_quality::{BandLabel, ModelStates, Remeasurement, TraceState, stage_at_kill};

mod class_terms;
use class_terms::ShardRunners;

/// Each OMC model's shard in a (merged) reference file (0 when unsharded).
pub(super) fn model_shards(reference: &serde_json::Value) -> BTreeMap<String, u32> {
    reference
        .get("models")
        .and_then(serde_json::Value::as_object)
        .into_iter()
        .flatten()
        .map(|(model, entry)| {
            let shard = entry
                .get("shard")
                .and_then(serde_json::Value::as_u64)
                .and_then(|shard| u32::try_from(shard).ok())
                .unwrap_or(0);
            (model.clone(), shard)
        })
        .collect()
}

/// Mark each re-measured model's stage times with its re-measurement (the
/// merged reference's `remeasured`), so a stage killed again is final.
pub(super) fn apply_remeasurements(
    states: &mut ModelStates,
    reference: &serde_json::Value,
) -> io::Result<()> {
    let Some(remeasured) = reference.get("remeasured") else {
        return Ok(());
    };
    let remeasured: BTreeMap<String, Remeasurement> = serde_json::from_value(remeasured.clone())
        .map_err(|error| io::Error::other(format!("remeasured: {error}")))?;
    for (model, remeasurement) in remeasured {
        if let Some(state) = states.get_mut(&model) {
            state.stage_seconds.remeasured = Some(remeasurement);
        }
    }
    Ok(())
}

/// Judge every re-measured stage that completed: its own time divided by
/// the shard's speed must fit the stage's configured budget. Over it, the
/// stage counts as killed again (a stage drop); with no trusted speed it
/// cannot conclude (inconclusive). The shard-side factor only bounds wall time,
/// so a raised budget, the cap before the first frame included, never passes a
/// slowdown by itself. A Sim stage over its budget on a CPU class that charges
/// for subnormal arithmetic is judged on its charge-free time, by the same
/// run's flushed control ([`ShardRunners::judge_sim`]); without a control that
/// decides it, it is inconclusive, never a pass.
pub(super) fn judge_remeasured_stages(
    states: &mut ModelStates,
    results: &[MslModelResult],
    gauge: Result<&SpeedGauge, &str>,
    shards: &BTreeMap<String, u32>,
    budgets: PhaseBudgets,
    runners: &ShardRunners,
) {
    let results = results
        .iter()
        .map(|result| (result.model_name.as_str(), result))
        .collect::<HashMap<_, _>>();
    for (model, state) in states.iter_mut() {
        let timing = &state.stage_seconds;
        let (Some(remeasured), None) = (timing.remeasured.clone(), &timing.timeout_phase) else {
            continue;
        };
        let stage = remeasured.stage.clone();
        let result = results.get(model.as_str()).copied();
        let measured = result.and_then(|result| budgets.stage_time_and_budget(result, &stage));
        // An unknown stage has no time or budget: judged below, never skipped.
        let speed = match (gauge, shards.get(model)) {
            (Err(why), _) => Err(format!("{why}; re-run the shard jobs")),
            (Ok(gauge), Some(&shard)) => gauge
                .speed_for(model, shard)
                .map_err(|why| format!("{why}; re-run the shard job")),
            (Ok(_), None) => Err(format!("{model} has no OMC timing to place it on a shard")),
        };
        let verdict = match (measured, speed, result) {
            (Some(measured), Ok(speed), Some(result)) if stage == "Sim" => {
                match runners.judge_sim(
                    shards.get(model).copied(),
                    result,
                    measured,
                    speed,
                    remeasured.control(),
                ) {
                    SimVerdict::Fits => continue,
                    SimVerdict::Over => None,
                    SimVerdict::Inconclusive(why) => Some(why),
                }
            }
            (Some((seconds, budget)), Ok(speed), _)
                if seconds / speed <= budget && stage_at_kill(&stage).is_some() =>
            {
                continue;
            }
            (Some(_), Ok(_), _) => None,
            (None, _, _) => Some(format!(
                "{model}'s re-measured {stage} time was not recorded"
            )),
            (_, Err(why), _) => Some(why),
        };
        // A stage name this rule does not know (a renamed worker phase) is
        // never exempt: the model is held at the stage before compiling ends.
        let (reached, verdict) = match stage_at_kill(&stage) {
            Some(reached) => (reached, verdict),
            None => (
                rumoca_msl_quality::ModelStage::Compiled.min(state.stage),
                Some(format!(
                    "{model}'s re-measured stage {stage:?} is not a known stage"
                )),
            ),
        };
        state.stage = reached;
        state.stage_seconds.timeout_phase = Some(stage);
        state.stage_seconds.timing_inconclusive = verdict;
    }
}

/// Re-judge `states`' certification under rule B, with the gauge of the
/// frame, or the reason there is none.
pub(super) fn normalize_certification(
    states: &mut ModelStates,
    results: &[MslModelResult],
    gauge: Result<&SpeedGauge, &str>,
    shards: &BTreeMap<String, u32>,
    budgets: PhaseBudgets,
    runners: &ShardRunners,
) -> HashMap<String, TimingMarginEntry> {
    let results = results
        .iter()
        .map(|result| (result.model_name.as_str(), result))
        .collect::<HashMap<_, _>>();
    let mut measured = HashMap::new();
    for (model, state) in states.iter_mut() {
        // Every Simulated model carries its shard's speed, so its Sim time can
        // be read in the frame whatever its band; only a strict-high one is
        // judged for certification.
        let strict_high = state.trace == TraceState::Scored(BandLabel::High);
        if !strict_high && state.stage != rumoca_msl_quality::ModelStage::Simulated {
            continue;
        }
        let speed = match (gauge, shards.get(model)) {
            (Err(why), _) => Err(format!("{why}; re-run the shard jobs")),
            (Ok(gauge), Some(&shard)) => gauge
                .speed_for(model, shard)
                .map_err(|why| format!("{why}; re-run the shard job")),
            (Ok(_), None) => Err(format!("{model} has no OMC timing to place it on a shard")),
        };
        match speed {
            Ok(speed) => {
                state.stage_seconds.speed = Some(speed);
                if !strict_high {
                    state.certified = false;
                    continue;
                }
                let result = results.get(model.as_str()).copied();
                // A Sim stage judged on its charge-free time (its run's
                // control held on a charging class) is certified on it too:
                // its Sim budget is scaled by the slowdown the control shows.
                let slowdown = result.and_then(|result| {
                    runners.class_slowdown(
                        shards.get(model).copied(),
                        result,
                        state.stage_seconds.remeasured.as_ref(),
                    )
                });
                let budgets =
                    slowdown.map_or(budgets, |slowdown| budgets.with_simulation_factor(slowdown));
                let worst = result.and_then(|result| budgets.worst_share_at(result, speed));
                state.certified = worst
                    .as_ref()
                    .is_some_and(|worst| worst.budget_share <= CERTIFICATION_TIMING_MARGIN);
                if let Some(mut worst) = worst {
                    worst.speed = Some(speed);
                    measured.insert(model.clone(), worst);
                }
            }
            Err(why) => {
                state.certified = false;
                state.stage_seconds.timing_inconclusive = Some(why);
            }
        }
    }
    measured
}

/// The certified roster and the timing-margin roster, derived from the
/// states: one definition of certified for the snapshot, whichever path reads
/// it. Every strict-high model is in exactly one.
fn rosters_from_states(
    states: &ModelStates,
    results: &[MslModelResult],
    budgets: PhaseBudgets,
    measured: &HashMap<String, TimingMarginEntry>,
) -> (IndexSet<String>, IndexMap<String, TimingMarginEntry>) {
    let results = results
        .iter()
        .map(|result| (result.model_name.as_str(), result))
        .collect::<HashMap<_, _>>();
    let mut certified = IndexSet::new();
    let mut held = IndexMap::new();
    for (model, state) in states {
        if state.trace != TraceState::Scored(BandLabel::High) {
            continue;
        }
        if state.certified {
            certified.insert(model.clone());
            continue;
        }
        let timing = &state.stage_seconds;
        let worst = measured.get(model).cloned().or_else(|| {
            results
                .get(model.as_str())
                .and_then(|result| budgets.worst_share_at(result, timing.speed.unwrap_or(1.0)))
        });
        let (phase, budget_share) = worst.map_or(("unmeasured".to_string(), 0.0), |worst| {
            (worst.phase, worst.budget_share)
        });
        held.insert(
            model.clone(),
            TimingMarginEntry {
                phase,
                budget_share,
                speed: timing.speed,
                inconclusive: timing.timing_inconclusive.clone(),
            },
        );
    }
    (certified, held)
}

/// Read a JSON file that must exist, naming it on any failure: a missing
/// file is never read as an empty value, which would surface far downstream
/// as a misleading complaint about its contents.
pub(super) fn read_required_json(path: &Path, what: &str) -> io::Result<serde_json::Value> {
    let bytes = fs::read(path).map_err(|error| {
        io::Error::new(error.kind(), format!("{what} {}: {error}", path.display()))
    })?;
    serde_json::from_slice(&bytes)
        .map_err(|error| io::Error::other(format!("{what} {}: {error}", path.display())))
}

/// A frame's calibration references (model -> reference wall) and the gauge
/// of this run against them.
pub(super) type SpeedFrame = (BTreeMap<String, f64>, SpeedGauge);

/// Rule B's frame: its calibration references and the gauge of this run's OMC
/// calibration timings against them, or why the frame cannot be set (every
/// judgement on it is then inconclusive).
pub(super) fn shard_speed_frame(
    reference: &serde_json::Value,
    own: &serde_json::Value,
    promoted: Option<&serde_json::Value>,
) -> io::Result<Result<SpeedFrame, String>> {
    let timings = calibration_timings(reference);
    let references =
        frame_references(frame_baseline(promoted, own), &timings).map_err(io::Error::other)?;
    Ok(references.map(|references| {
        let gauge = SpeedGauge::new(&timings, &references);
        (references, gauge)
    }))
}

/// The baseline whose stored calibration references fix rule B's frame: the raw
/// promoted asset, unless it predates the frame (carries no references) while
/// the gate's own baseline, the checked-in one a migration selects, carries
/// them. A frame once set is never re-set from the runners one run happened to
/// draw; only when neither baseline carries references does this run set it.
fn frame_baseline<'a>(
    promoted: Option<&'a serde_json::Value>,
    own: &'a serde_json::Value,
) -> &'a serde_json::Value {
    let carries_frame =
        |baseline: &serde_json::Value| baseline.get("omc_calibration_references").is_some();
    match promoted {
        Some(promoted) if carries_frame(promoted) || !carries_frame(own) => promoted,
        _ => own,
    }
}

/// The states a run records, and the two rosters they give. A run off the
/// frame decides no certification, so each state carries what `judged_against`
/// holds (`carried_states`); `current` is the snapshot so far. The rosters are
/// derived from the decided states here and nowhere else, so the states, the
/// certified roster and the held models always agree.
fn decided_states_and_rosters(
    states: ModelStates,
    results: &[MslModelResult],
    budgets: PhaseBudgets,
    current: &serde_json::Value,
    judged_against: &serde_json::Value,
    evidence_root: &Path,
    measured: &HashMap<String, TimingMarginEntry>,
) -> io::Result<(
    ModelStates,
    IndexSet<String>,
    IndexMap<String, TimingMarginEntry>,
)> {
    let states = carried_states(current, judged_against, &states, evidence_root)
        .map_err(io::Error::other)?
        .unwrap_or(states);
    let (certified, held) = rosters_from_states(&states, results, budgets, measured);
    Ok((states, certified, held))
}

/// Apply rule B to the `model_states` just written into `root`.
pub(super) fn insert_normalized_certification(
    root: &mut serde_json::Map<String, serde_json::Value>,
    summary: &MslSummary,
    budgets: PhaseBudgets,
) -> io::Result<()> {
    let Some(states) = root.get("model_states") else {
        return Ok(());
    };
    let mut states: ModelStates = serde_json::from_value(states.clone())
        .map_err(|error| io::Error::other(format!("model_states: {error}")))?;
    // Both files must exist here: this runs only when parity was measured, so
    // the OMC reference was written, and every run judges against a baseline.
    let reference = read_required_json(&omc_simulation_reference_path(), "OMC reference")?;
    apply_remeasurements(&mut states, &reference)?;
    if let Some(windows) = reference.get("shard_timing_windows") {
        for window in windows.as_array().into_iter().flatten() {
            println!(
                "MSL rule B: shard {} rumoca {} .. OMC {}: gap {} s",
                window["shard"], window["rumoca"], window["omc"], window["gap_seconds"]
            );
        }
        root.insert("shard_timing_windows".to_string(), windows.clone());
    }
    let own = read_required_json(&msl_quality_baseline_path(), "rule B baseline")?;
    let promoted = promoted_baseline_file()
        .map(|path| read_required_json(&path, "rule B promoted baseline"))
        .transpose()?;
    let frame = shard_speed_frame(&reference, &own, promoted.as_ref())?;
    let gauge = frame
        .as_ref()
        .map(|(_, gauge)| gauge.clone())
        .map_err(Clone::clone);
    let references = frame.map(|(references, _)| references);
    let shards = model_shards(&reference);
    let runners = ShardRunners::read(&reference)?;
    judge_remeasured_stages(
        &mut states,
        &summary.model_results,
        gauge.as_ref().map_err(|why| why.as_str()),
        &shards,
        budgets,
        &runners,
    );
    let measured = normalize_certification(
        &mut states,
        &summary.model_results,
        gauge.as_ref().map_err(|why| why.as_str()),
        &shards,
        budgets,
        &runners,
    );
    // Decided against the baseline the per-model gate and the promotion judge
    // against.
    let (states, certified, held) = decided_states_and_rosters(
        states,
        &summary.model_results,
        budgets,
        &serde_json::Value::Object(root.clone()),
        promoted.as_ref().unwrap_or(&own),
        &msl_workspace_root(),
        &measured,
    )?;
    let to_value = |value: serde_json::Result<serde_json::Value>| {
        value.map_err(|error| {
            io::Error::other(format!("failed to serialize rule B output: {error}"))
        })
    };
    root.insert(
        "model_states".to_string(),
        to_value(serde_json::to_value(states))?,
    );
    root.insert(
        "certified_strict_high_models".to_string(),
        to_value(serde_json::to_value(&certified))?,
    );
    root.insert(
        "timing_margin_models".to_string(),
        to_value(serde_json::to_value(&held))?,
    );
    // No frame, no references: a snapshot that could not set its frame does
    // not pass one on.
    if let Ok(references) = &references {
        root.insert(
            "omc_calibration_references".to_string(),
            to_value(serde_json::to_value(references))?,
        );
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_msl_quality::speed::{
        CALIBRATION_MODELS, FRAME_GATE_VERSION, OmcTiming, bootstrap_references,
    };
    use rumoca_msl_quality::{ModelStage, ModelState, Regression, StageSeconds};

    /// #771: the promoted asset predated the frame while the checked-in v15
    /// baseline the migration selected carried it. Reading the frame from the
    /// promoted asset re-set it from that run's median runner, two of four
    /// shards about 2x slow, and uncertified a model whose shard was slow.
    #[test]
    fn a_set_frame_is_read_from_the_baseline_that_carries_it() {
        let walls: Vec<(&str, f64)> = CALIBRATION_MODELS
            .iter()
            .map(|model| (*model, 4.0))
            .collect();
        let stored: BTreeMap<String, f64> = walls
            .iter()
            .map(|(model, wall)| ((*model).to_string(), *wall))
            .collect();
        let own = serde_json::json!({
            "quality_gate_version": FRAME_GATE_VERSION,
            "omc_calibration_references": stored,
        });
        let predating = serde_json::json!({ "quality_gate_version": FRAME_GATE_VERSION - 1 });
        assert_eq!(frame_baseline(Some(&predating), &own), &own);
        assert_eq!(frame_baseline(None, &own), &own);
        let promoted = own.clone();
        assert!(std::ptr::eq(
            frame_baseline(Some(&promoted), &own),
            &promoted
        ));
        let bare = predating.clone();
        assert!(std::ptr::eq(
            frame_baseline(Some(&predating), &bare),
            &predating
        ));
        // The selected frame is the stored one, not one this run would set
        // from shards running 2x slower than when it was set.
        let slow: Vec<OmcTiming> = walls
            .iter()
            .map(|(model, wall)| OmcTiming {
                model: (*model).to_string(),
                shard: 1,
                wall_seconds: wall * 2.0,
                fresh: true,
            })
            .collect();
        let frame = frame_references(frame_baseline(Some(&predating), &own), &slow)
            .unwrap()
            .unwrap();
        assert_eq!(frame, stored);
        let speed = SpeedGauge::new(&slow, &frame)
            .speed_for(CALIBRATION_MODELS[0], 1)
            .unwrap();
        assert!((speed - 2.0).abs() < 1e-9, "{speed}");
    }

    /// Budgets of CI: 45 s per phase, 45 s for the run.
    fn budgets() -> PhaseBudgets {
        PhaseBudgets::new(45.0, 45.0).unwrap()
    }

    fn strict_high() -> ModelState {
        ModelState {
            stage: ModelStage::Simulated,
            outcome: None,
            trace: TraceState::Scored(BandLabel::High),
            compared_channels: 4,
            trace_violation_mass: Some(0.0),
            mean_channel_bounded_l1: Some(0.0),
            certified: true,
            certified_at: None,
            ranked_mean_channel_bounded_l1: None,
            ranked_trace_violation_mass: None,
            roster: false,
            stage_seconds: StageSeconds::default(),
        }
    }

    fn result(model: &str, run_seconds: f64) -> MslModelResult {
        let mut result = phase_error_result(model.to_string(), "Success", None, None);
        result.sim_run_seconds = Some(run_seconds);
        result
    }

    /// The calibration set timed on `shard` at `speed` times its reference.
    fn calibrated(shard: u32, speed: f64) -> Vec<OmcTiming> {
        CALIBRATION_MODELS
            .iter()
            .enumerate()
            .map(|(i, model)| OmcTiming {
                shard,
                model: (*model).to_string(),
                wall_seconds: (2.0 + i as f64) * speed,
                fresh: true,
            })
            .collect()
    }

    fn judged(
        states: &mut ModelStates,
        results: &[MslModelResult],
        timings: &[OmcTiming],
        references: &BTreeMap<String, f64>,
        shards: &[(&str, u32)],
    ) -> HashMap<String, TimingMarginEntry> {
        let shards = shards.iter().map(|(m, s)| (m.to_string(), *s)).collect();
        let gauge = SpeedGauge::new(timings, references);
        normalize_certification(
            states,
            results,
            Ok(&gauge),
            &shards,
            budgets(),
            &ShardRunners::default(),
        )
    }

    #[test]
    fn a_slow_runner_no_longer_uncertifies_a_model() {
        // CauerLowPassSC on a runner 2.46x the frame's: 42.9 s reads 17.4 s.
        let references = bootstrap_references(&calibrated(1, 1.0)).unwrap();
        let mut states = ModelStates::from([("Cauer".to_string(), strict_high())]);
        judged(
            &mut states,
            &[result("Cauer", 42.9)],
            &calibrated(3, 2.46),
            &references,
            &[("Cauer", 3)],
        );
        assert!(
            states["Cauer"].certified,
            "{:?}",
            states["Cauer"].stage_seconds
        );
        let speed = states["Cauer"].stage_seconds.speed.unwrap();
        assert!((speed - 2.46).abs() < 1e-9, "{speed}");
    }

    /// The promoted asset of fdbc7c1f8: 48 of its 382 Simulated rows carried
    /// no speed, all of them not scored high (47 policy-excluded, one
    /// deviation), RoomCO2WithControls among them, so no gate could read
    /// their Sim time in the frame. Every Simulated model gets its shard's
    /// speed; only a strict-high one is judged for certification.
    #[test]
    fn every_simulated_model_carries_its_shard_speed_whatever_its_band() {
        let references = bootstrap_references(&calibrated(1, 1.0)).unwrap();
        let mut excluded = strict_high();
        excluded.trace = TraceState::Unscored(rumoca_msl_quality::UnscoredCause::PolicyExcluded(
            rumoca_msl_quality::TraceExceptionKind::ReferenceFailure,
        ));
        excluded.certified = false;
        let mut deviation = strict_high();
        deviation.trace = TraceState::Scored(BandLabel::Deviation);
        deviation.certified = false;
        let mut states = ModelStates::from([
            ("Excluded".to_string(), excluded),
            ("Deviation".to_string(), deviation),
        ]);
        judged(
            &mut states,
            &[result("Excluded", 31.8), result("Deviation", 10.0)],
            &calibrated(2, 1.32),
            &references,
            &[("Excluded", 2), ("Deviation", 2)],
        );
        for model in ["Excluded", "Deviation"] {
            let state = &states[model];
            let speed = state.stage_seconds.speed;
            assert!(
                speed.is_some_and(|speed| (speed - 1.32).abs() < 1e-9),
                "{model}: {speed:?}"
            );
            assert!(!state.certified, "{model} is not strict-high");
        }
    }

    #[test]
    fn a_genuine_slowdown_on_a_nominal_runner_still_uncertifies() {
        let references = bootstrap_references(&calibrated(1, 1.0)).unwrap();
        let timings = calibrated(1, 1.0);
        let run = |seconds: f64| {
            let mut states = ModelStates::from([("M".to_string(), strict_high())]);
            judged(
                &mut states,
                &[result("M", seconds)],
                &timings,
                &references,
                &[("M", 1)],
            );
            states.remove("M").unwrap()
        };
        // 16 s certifies; a 2x rumoca slowdown (32 s, over the 22.5 s margin) does not.
        assert!(run(16.0).certified);
        let slow = run(32.0);
        assert!(!slow.certified);
        assert_eq!(slow.stage_seconds.timing_inconclusive, None);
        // A fast runner tightens the margin: 16 s at k = 0.4 reads 40 s.
        let mut states = ModelStates::from([("M".to_string(), strict_high())]);
        judged(
            &mut states,
            &[result("M", 16.0)],
            &calibrated(2, 0.4),
            &references,
            &[("M", 2)],
        );
        assert!(!states["M"].certified);
    }

    #[test]
    fn an_untrusted_gauge_is_inconclusive_and_says_what_to_do() {
        let references = bootstrap_references(&calibrated(1, 1.0)).unwrap();
        let mut stale = calibrated(3, 2.46);
        stale.iter_mut().for_each(|timing| timing.fresh = false);
        let mut states = ModelStates::from([("Cauer".to_string(), strict_high())]);
        judged(
            &mut states,
            &[result("Cauer", 10.0)],
            &stale,
            &references,
            &[("Cauer", 3)],
        );
        let state = &states["Cauer"];
        assert!(!state.certified);
        let why = state.stage_seconds.timing_inconclusive.as_deref().unwrap();
        assert!(
            why.contains("shard 3") && why.contains("fewer than 30"),
            "{why}"
        );
        assert!(why.ends_with("re-run the shard job"), "{why}");
    }

    #[test]
    fn the_frame_a_run_sets_is_the_one_it_certifies_in() {
        // No stored references: the frame is this run's median runner, and the
        // next run reading the stored references at the same speeds judges the
        // same model the same way.
        let mut timings = calibrated(1, 1.0);
        timings.extend(calibrated(2, 2.3));
        let references = bootstrap_references(&timings).unwrap();
        let certify = |references: &BTreeMap<String, f64>| {
            let mut states = ModelStates::from([("M".to_string(), strict_high())]);
            judged(
                &mut states,
                &[result("M", 30.0)],
                &timings,
                references,
                &[("M", 2)],
            );
            states.remove("M").unwrap()
        };
        let first = certify(&references);
        let stored: BTreeMap<String, f64> =
            serde_json::from_value(serde_json::to_value(&references).unwrap()).unwrap();
        let next = certify(&stored);
        assert_eq!(first.certified, next.certified);
        assert_eq!(first.stage_seconds.speed, next.stage_seconds.speed);
        // 30 s on the 2.3x runner reads 30 / (2.3 / 1.65) = 21.5 s: certified.
        assert!(first.certified);
    }

    #[test]
    fn a_merged_reference_gives_each_shards_calibration_and_model_shard() {
        let reference = serde_json::json!({
            "calibration_by_shard": {
                "3": { "fresh": true, "models": {
                    "A": { "status": "success", "omc_wall_seconds": 2.0 },
                    "B": { "status": "failed", "omc_wall_seconds": 9.0 },
                } },
                "4": { "fresh": false, "models": { "A": { "status": "success", "omc_wall_seconds": 3.0 } } },
            },
            "models": { "M": { "shard": 3 }, "N": {} },
        });
        let timings = calibration_timings(&reference);
        assert_eq!(timings.len(), 2);
        assert!(
            timings
                .iter()
                .any(|t| t.shard == 3 && t.fresh && t.model == "A")
        );
        assert!(timings.iter().any(|t| t.shard == 4 && !t.fresh));
        let shards = model_shards(&reference);
        assert_eq!((shards["M"], shards["N"]), (3, 0));
        // An unsharded run: its own section, fresh when it carries the file's run.
        let single = serde_json::json!({
            "timing_run": { "run_id": "1" },
            "calibration_timings": { "context": { "run": { "run_id": "1" } }, "models": {
                "A": { "status": "success", "omc_wall_seconds": 2.0 } } },
        });
        let timings = calibration_timings(&single);
        assert_eq!(timings.len(), 1);
        assert!(timings[0].fresh && timings[0].shard == 0);
    }

    #[test]
    fn the_rosters_are_the_states_certification() {
        let references = bootstrap_references(&calibrated(1, 1.0)).unwrap();
        let mut states = ModelStates::from([
            ("Cauer".to_string(), strict_high()),
            ("Slow".to_string(), strict_high()),
        ]);
        let results = [result("Cauer", 42.9), result("Slow", 80.0)];
        let measured = judged(
            &mut states,
            &results,
            &calibrated(3, 2.46),
            &references,
            &[("Cauer", 3), ("Slow", 3)],
        );
        let (certified, held) = rosters_from_states(&states, &results, budgets(), &measured);
        let expected = states
            .iter()
            .filter(|(_, state)| state.certified)
            .map(|(model, _)| model.clone())
            .collect::<IndexSet<_>>();
        assert_eq!(certified, expected);
        assert_eq!(certified, IndexSet::from(["Cauer".to_string()]));
        let slow = &held["Slow"];
        assert_eq!(slow.phase, "Sim");
        assert!((slow.speed.unwrap() - 2.46).abs() < 1e-9);
        assert!((slow.budget_share - 80.0 / slow.speed.unwrap() / 45.0).abs() < 1e-12);
        assert_eq!(certified.len() + held.len(), 2);
    }

    /// A run off the frame decides no certification, and the rosters follow
    /// the decided states: a certification the baseline holds is carried
    /// onto the certified roster whatever the run's share, and one the run
    /// would gain is held back.
    #[test]
    fn the_rosters_follow_the_certifications_a_run_off_the_frame_carries() {
        let references = bootstrap_references(&calibrated(1, 1.0)).unwrap();
        let mut states = ModelStates::from([
            ("Cauer".to_string(), strict_high()),
            ("Slow".to_string(), strict_high()),
        ]);
        let results = [result("Cauer", 42.9), result("Slow", 80.0)];
        // Shard 3 ran at 2.46 of the frame: Cauer is within its margin there
        // and Slow is not.
        let measured = judged(
            &mut states,
            &results,
            &calibrated(3, 2.46),
            &references,
            &[("Cauer", 3), ("Slow", 3)],
        );
        assert!(states["Cauer"].certified && !states["Slow"].certified);
        // The baseline decided the opposite, at frame speed.
        let decided_at_frame_speed = |certified: bool| {
            let mut state = strict_high();
            state.certified = certified;
            state.certified_at = Some(1.0);
            state.stage_seconds.speed = Some(1.0);
            state
        };
        let snapshot = |states: &ModelStates| {
            serde_json::json!({
                "quality_gate_version": MSL_QUALITY_GATE_VERSION,
                "model_states": states,
            })
        };
        let baseline = snapshot(&ModelStates::from([
            ("Cauer".to_string(), decided_at_frame_speed(false)),
            ("Slow".to_string(), decided_at_frame_speed(true)),
        ]));
        let (states, certified, held) = decided_states_and_rosters(
            states.clone(),
            &results,
            budgets(),
            &snapshot(&states),
            &baseline,
            Path::new("."),
            &measured,
        )
        .unwrap();
        assert_eq!(certified, IndexSet::from(["Slow".to_string()]));
        assert_eq!(states["Slow"].certified_at, Some(1.0));
        // Cauer's share is within the margin; it is held because its run
        // decided nothing.
        let cauer = &held["Cauer"];
        assert!(cauer.budget_share <= CERTIFICATION_TIMING_MARGIN);
        assert!((cauer.speed.unwrap() - 2.46).abs() < 1e-9);
        assert_eq!(certified.len() + held.len(), 2);
    }

    #[test]
    fn only_a_baseline_older_than_the_frame_may_set_one() {
        let timings = calibrated(1, 1.0);
        let at = |version: u64| serde_json::json!({ "quality_gate_version": version });
        // The first crossing into rule B sets the frame from this run.
        assert!(
            frame_references(&at(FRAME_GATE_VERSION - 1), &timings)
                .unwrap()
                .is_ok()
        );
        // A rule-B baseline that lost its references is refused.
        let error = frame_references(&at(FRAME_GATE_VERSION), &timings).unwrap_err();
        assert!(
            error.to_string().contains("must carry its frame"),
            "{error}"
        );
        assert!(frame_references(&serde_json::json!({}), &timings).is_err());
        // Stored references are used as they are, if they are the pinned set.
        let references = bootstrap_references(&timings).unwrap();
        let mut stored = at(FRAME_GATE_VERSION);
        stored["omc_calibration_references"] = serde_json::to_value(&references).unwrap();
        assert_eq!(
            frame_references(&stored, &[]).unwrap(),
            Ok(references.clone())
        );
        let mut drifted = references;
        drifted.remove(CALIBRATION_MODELS[0]);
        stored["omc_calibration_references"] = serde_json::to_value(&drifted).unwrap();
        assert!(frame_references(&stored, &[]).is_err());
    }

    #[test]
    fn a_frame_that_cannot_be_set_leaves_certification_inconclusive() {
        let mut timings = calibrated(1, 1.0);
        timings.retain(|timing| timing.model != CALIBRATION_MODELS[0]);
        let at = serde_json::json!({ "quality_gate_version": FRAME_GATE_VERSION - 1 });
        let why = frame_references(&at, &timings).unwrap().unwrap_err();
        let mut states = ModelStates::from([("M".to_string(), strict_high())]);
        let shards = BTreeMap::from([("M".to_string(), 1)]);
        normalize_certification(
            &mut states,
            &[result("M", 1.0)],
            Err(&why),
            &shards,
            budgets(),
            &ShardRunners::default(),
        );
        let state = &states["M"];
        assert!(!state.certified);
        let reason = state.stage_seconds.timing_inconclusive.as_deref().unwrap();
        assert!(
            reason.contains("cannot set the frame") && reason.ends_with("re-run the shard jobs"),
            "{reason}"
        );
    }

    #[test]
    fn a_re_measurement_from_the_merged_reference_marks_the_state() {
        let mut states = ModelStates::from([("Killed".to_string(), strict_high())]);
        let reference = serde_json::json!({ "remeasured": {
            "Killed": { "stage": "Sim", "factor": 2.46, "speed": 2.46 },
            "Elsewhere": { "stage": "Sim", "factor": 3.0 },
        } });
        apply_remeasurements(&mut states, &reference).unwrap();
        let remeasured = states["Killed"].stage_seconds.remeasured.as_ref().unwrap();
        assert_eq!(
            (remeasured.stage.as_str(), remeasured.factor),
            ("Sim", 2.46)
        );
        let typo =
            serde_json::json!({ "remeasured": { "Killed": { "stage": "Sim", "factr": 2.0 } } });
        assert!(apply_remeasurements(&mut states, &typo).is_err());
    }

    /// A strict-high model whose killed Sim was re-measured and completed in
    /// `run_seconds`.
    fn remeasured_sim(run_seconds: f64) -> (ModelState, MslModelResult) {
        let mut state = strict_high();
        state.stage_seconds.remeasured = Some(Remeasurement {
            stage: "Sim".to_string(),
            factor: 3.0,
            speed: None,
            control: None,
            control_missing: None,
        });
        (state, result("M", run_seconds))
    }

    fn judged_remeasured(run_seconds: f64, gauge: Result<&SpeedGauge, &str>) -> ModelState {
        let (state, result) = remeasured_sim(run_seconds);
        let mut states = ModelStates::from([("M".to_string(), state)]);
        let shards = BTreeMap::from([("M".to_string(), 1)]);
        judge_remeasured_stages(
            &mut states,
            &[result],
            gauge,
            &shards,
            budgets(),
            &ShardRunners::default(),
        );
        states.remove("M").unwrap()
    }

    #[test]
    fn a_re_measured_stage_is_judged_on_its_normalized_time_at_the_merge() {
        use rumoca_msl_quality::{ReviewedChanges, Transition, transitions};
        // The first crossing: the frame set at the merge, this shard at k = 1.
        let timings = calibrated(1, 1.0);
        let references = bootstrap_references(&timings).unwrap();
        let gauge = SpeedGauge::new(&timings, &references);
        let before = ModelStates::from([("M".to_string(), strict_high())]);
        let judge = |state: ModelState| {
            let after = ModelStates::from([("M".to_string(), state)]);
            transitions(&before, &after, &ReviewedChanges::default())
                .remove("M")
                .unwrap()
        };
        // Completed at 2.5x the 45 s budget under the 3x cap: a slowdown, refused.
        let slow = judged_remeasured(112.5, Ok(&gauge));
        assert_eq!(slow.stage_seconds.timeout_phase.as_deref(), Some("Sim"));
        assert!(matches!(
            judge(slow),
            Transition::Regressed(Regression::StageDropped { .. })
        ));
        // Completed inside the budget: judged as a completion.
        let fine = judged_remeasured(40.0, Ok(&gauge));
        assert_eq!(fine.stage_seconds.timeout_phase, None);
        assert_eq!(judge(fine), Transition::Unchanged);
        // On a 2.46x runner, 100 s is 40.7 s in the frame: a completion.
        let slow_runner = calibrated(1, 2.46);
        let gauge = SpeedGauge::new(&slow_runner, &references);
        assert_eq!(
            judged_remeasured(100.0, Ok(&gauge))
                .stage_seconds
                .timeout_phase,
            None
        );
        // No trusted speed: it cannot conclude.
        let untrusted = judged_remeasured(40.0, Err("cannot set the frame"));
        assert_eq!(judge(untrusted), Transition::Inconclusive("watchdog kill"));
    }

    /// Shard 1 on a runner that charges x245 for a subnormal multiply, or on
    /// one that does not.
    fn runners(r_s: f64) -> ShardRunners {
        ShardRunners::read(&serde_json::json!({
            "runner_by_shard": { "1": { "cpu": "Intel(R) Xeon(R) 6975P-C", "r_s": r_s } }
        }))
        .unwrap()
    }

    /// Lightning on the Xeon at k = 1: its killed Sim re-measured at 109 s in
    /// 68,244 steps, with the run's flushed control (or why it has none),
    /// judged and certified as the merge does, then its transition from a
    /// certification decided in the frame.
    fn lightning_on_the_xeon(
        control: Result<rumoca_msl_quality::class_cost::FlushedControl, &str>,
        runners: &ShardRunners,
    ) -> (
        rumoca_msl_quality::Transition,
        Option<String>,
        Option<TimingMarginEntry>,
    ) {
        use rumoca_msl_quality::{ReviewedChanges, transitions};
        let timings = calibrated(1, 1.0);
        let references = bootstrap_references(&timings).unwrap();
        let gauge = SpeedGauge::new(&timings, &references);
        let (mut state, mut result) = remeasured_sim(109.0);
        let remeasured = state.stage_seconds.remeasured.as_mut().unwrap();
        match control {
            Ok(control) => remeasured.control = Some(control),
            Err(why) => remeasured.control_missing = Some(why.to_string()),
        }
        result.sim_settings = Some(rumoca_worker::WorkerSimSettings {
            execution: None,
            requested_solver: "auto".to_string(),
            integrator: "bdf".to_string(),
            rtol: 1e-6,
            atol: 1e-6,
            output_intervals: None,
            output_points: 27,
            steps: 68_244,
            events: 0,
        });
        let mut states = ModelStates::from([("M".to_string(), state)]);
        let shards = BTreeMap::from([("M".to_string(), 1)]);
        let results = [result];
        judge_remeasured_stages(
            &mut states,
            &results,
            Ok(&gauge),
            &shards,
            budgets(),
            runners,
        );
        let measured = normalize_certification(
            &mut states,
            &results,
            Ok(&gauge),
            &shards,
            budgets(),
            runners,
        );
        let (_, mut held) = rosters_from_states(&states, &results, budgets(), &measured);
        let mut before = strict_high();
        before.certified_at = Some(1.0);
        let before = ModelStates::from([("M".to_string(), before)]);
        let transition = transitions(&before, &states, &ReviewedChanges::default())
            .remove("M")
            .unwrap();
        (
            transition,
            states["M"].stage_seconds.timing_inconclusive.clone(),
            held.shift_remove("M"),
        )
    }

    fn flushed(steps: u64, run_seconds: f64) -> rumoca_msl_quality::class_cost::FlushedControl {
        rumoca_msl_quality::class_cost::FlushedControl { steps, run_seconds }
    }

    /// A charging class's control that holds passes the stage and keeps its
    /// certification: both read the Sim stage on its charge-free time.
    #[test]
    fn a_holding_control_passes_and_certifies_on_the_charge_free_time() {
        use rumoca_msl_quality::Transition;
        assert_eq!(
            lightning_on_the_xeon(Ok(flushed(67_526, 20.0)), &runners(245.0)).0,
            Transition::Unchanged
        );
    }

    #[test]
    fn timing_margin_reports_the_same_charge_free_share_that_certification_used() {
        use rumoca_msl_quality::Transition;
        let (transition, _, margin) =
            lightning_on_the_xeon(Ok(flushed(67_526, 24.0)), &runners(245.0));
        assert_eq!(transition, Transition::Regressed(Regression::Uncertified));
        let margin = margin.unwrap();
        assert_eq!(margin.phase, "Sim");
        let expected = 24.0 * 68_244.0 / 67_526.0 / 45.0;
        assert!((margin.budget_share - expected).abs() < 1e-12);
    }

    /// A slowdown of rumoca shows in the flushed time too: the stage drops.
    #[test]
    fn a_slowdown_in_the_flushed_time_drops_the_stage() {
        use rumoca_msl_quality::Transition;
        assert!(matches!(
            lightning_on_the_xeon(Ok(flushed(67_526, 60.0)), &runners(245.0)).0,
            Transition::Regressed(Regression::StageDropped { .. })
        ));
    }

    /// A control outside the step band, or none at all, decides nothing: the
    /// stage is inconclusive, never a pass.
    #[test]
    fn a_control_that_cannot_decide_leaves_the_stage_inconclusive() {
        use rumoca_msl_quality::Transition;
        for (control, named) in [
            (Ok(flushed(64_000, 20.0)), "outside the 5% band"),
            (
                Err("the deadline passed"),
                "did not run: the deadline passed",
            ),
        ] {
            let (transition, why, _) = lightning_on_the_xeon(control, &runners(245.0));
            assert_eq!(transition, Transition::Inconclusive("watchdog kill"));
            // The state names why, so the reason reaches the output.
            let why = why.expect("an inconclusive stage says why");
            assert!(why.contains(named), "{why}");
        }
    }

    /// On a class that does not charge, or with no recorded class, the stage
    /// is judged as before, whatever a control says.
    #[test]
    fn a_class_that_does_not_charge_is_judged_as_before() {
        use rumoca_msl_quality::Transition;
        for runners in [runners(1.0), ShardRunners::default()] {
            assert!(matches!(
                lightning_on_the_xeon(Ok(flushed(67_526, 20.0)), &runners).0,
                Transition::Regressed(Regression::StageDropped { .. })
            ));
        }
    }

    #[test]
    fn an_unknown_re_measured_stage_is_never_exempt() {
        use rumoca_msl_quality::{ReviewedChanges, Transition, transitions};
        let timings = calibrated(1, 1.0);
        let references = bootstrap_references(&timings).unwrap();
        let gauge = SpeedGauge::new(&timings, &references);
        let (mut state, result) = remeasured_sim(10.0);
        state.stage_seconds.remeasured.as_mut().unwrap().stage = "Simulate".to_string();
        let mut states = ModelStates::from([("M".to_string(), state)]);
        let shards = BTreeMap::from([("M".to_string(), 1)]);
        judge_remeasured_stages(
            &mut states,
            &[result],
            Ok(&gauge),
            &shards,
            budgets(),
            &ShardRunners::default(),
        );
        let why = states["M"]
            .stage_seconds
            .timing_inconclusive
            .clone()
            .unwrap();
        assert!(why.contains("\"Simulate\" is not a known stage"), "{why}");
        let before = ModelStates::from([("M".to_string(), strict_high())]);
        let transition = transitions(&before, &states, &ReviewedChanges::default()).remove("M");
        assert_eq!(transition, Some(Transition::Inconclusive("watchdog kill")));
    }

    #[test]
    fn a_missing_required_file_is_refused_with_its_path() {
        let dir = std::env::temp_dir().join(format!("msl-rule-b-read-{}", std::process::id()));
        fs::create_dir_all(&dir).unwrap();
        let missing = dir.join("nix-sandbox/crates/rumoca-test-msl/msl_quality_baseline.json");
        let error = read_required_json(&missing, "rule B baseline").unwrap_err();
        let text = error.to_string();
        assert_eq!(error.kind(), io::ErrorKind::NotFound);
        assert!(
            text.contains("rule B baseline") && text.contains(&missing.display().to_string()),
            "{text}"
        );
        assert!(!text.contains("quality_gate_version"), "{text}");
        let broken = dir.join("broken.json");
        fs::write(&broken, "{").unwrap();
        let text = read_required_json(&broken, "OMC reference")
            .unwrap_err()
            .to_string();
        assert!(
            text.contains("OMC reference") && text.contains("broken.json"),
            "{text}"
        );
        let good = dir.join("good.json");
        fs::write(&good, r#"{"quality_gate_version": 14}"#).unwrap();
        assert_eq!(
            read_required_json(&good, "x").unwrap()["quality_gate_version"],
            14
        );
        let _ = fs::remove_dir_all(&dir);
    }

    #[test]
    fn the_checked_in_baseline_is_found_from_the_checkout_not_the_build_path() {
        let root = std::env::temp_dir().join(format!("msl-checkout-{}", std::process::id()));
        let crate_dir = root.join("crates/rumoca-test-msl");
        let nested = crate_dir.join("target/msl/results");
        fs::create_dir_all(&nested).unwrap();
        fs::write(root.join("Cargo.toml"), "[workspace]\nmembers = []\n").unwrap();
        fs::write(crate_dir.join("Cargo.toml"), "[package]\nname = \"x\"\n").unwrap();
        assert_eq!(workspace_crate_from(&nested), Some(crate_dir.clone()));
        assert_eq!(workspace_crate_from(&root), Some(crate_dir));
        // Outside any checkout there is no runtime answer.
        assert_eq!(
            workspace_crate_from(&std::env::temp_dir().join("nowhere-at-all")),
            None
        );
        let _ = fs::remove_dir_all(&root);
    }
}
