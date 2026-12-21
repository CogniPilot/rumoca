use super::*;

mod ranking;

fn simulated(band: BandLabel, channels: usize) -> ModelState {
    ModelState {
        stage: ModelStage::Simulated,
        outcome: None,
        trace: TraceState::Scored(band),
        compared_channels: channels,
        trace_violation_mass: Some(0.0),
        mean_channel_bounded_l1: Some(0.0),
        certified: band == BandLabel::High,
        certified_at: None,
        ranked_mean_channel_bounded_l1: None,
        ranked_trace_violation_mass: None,
        roster: false,
        stage_seconds: StageSeconds::default(),
    }
}

fn failed(stage: ModelStage, outcome: &str) -> ModelState {
    ModelState {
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
        stage_seconds: StageSeconds::default(),
    }
}

fn unscored(cause: UnscoredCause) -> ModelState {
    ModelState {
        trace: TraceState::Unscored(cause),
        compared_channels: 0,
        trace_violation_mass: None,
        mean_channel_bounded_l1: None,
        certified: false,
        ..simulated(BandLabel::High, 0)
    }
}

fn one(before: ModelState, after: ModelState) -> Transition {
    one_reviewed(before, after, &ReviewedChanges::default())
}

fn one_reviewed(before: ModelState, after: ModelState, reviewed: &ReviewedChanges) -> Transition {
    let before = ModelStates::from([("M".to_string(), before)]);
    let after = ModelStates::from([("M".to_string(), after)]);
    transitions(&before, &after, reviewed).remove("M").unwrap()
}

#[test]
fn a_model_that_newly_compiles_and_fails_later_is_progress() {
    // CascodeCircuit: it used to fail lowering, and now fails initialization.
    let transition = one(
        failed(ModelStage::FailedAt(CompilePhase::ToDae), "EC004"),
        failed(ModelStage::Compiled, "ic_solver_fail"),
    );
    assert_eq!(transition, Transition::Progressed);
}

#[test]
fn a_stage_drop_is_a_regression_unless_a_watchdog_killed_it() {
    let dropped = one(
        simulated(BandLabel::High, 10),
        failed(ModelStage::Initialized, "sim_solver_fail"),
    );
    assert!(matches!(
        dropped,
        Transition::Regressed(Regression::StageDropped { .. })
    ));
    let mut killed = failed(ModelStage::Initialized, "sim_timeout");
    killed.stage_seconds.timeout_phase = Some("Sim".to_string());
    assert!(matches!(
        one(simulated(BandLabel::High, 10), killed),
        Transition::Inconclusive(_)
    ));
}

#[test]
fn a_model_that_compiles_and_then_fails_initialization_regresses() {
    // HeatExchangerSimulation on one run: it compiled, so the compile
    // ceiling judges its time, and its failed initialization is a stage drop
    // here, whatever its time.
    assert!(matches!(
        one(
            simulated(BandLabel::High, 10),
            failed(ModelStage::Compiled, "ic_solver_fail"),
        ),
        Transition::Regressed(Regression::StageDropped { .. })
    ));
}

#[test]
fn a_lower_band_or_fewer_channels_while_scored_is_a_regression() {
    assert!(matches!(
        one(
            simulated(BandLabel::High, 10),
            simulated(BandLabel::Deviation, 10)
        ),
        Transition::Regressed(Regression::BandDropped { .. })
    ));
    assert!(matches!(
        one(
            simulated(BandLabel::Near, 10),
            simulated(BandLabel::Near, 9)
        ),
        Transition::Regressed(Regression::ChannelsDropped { from: 10, to: 9 })
    ));
    // A compiler rename lands with a reviewed boundary that maps the set.
    let renamed = ReviewedChanges {
        channel_set_changes: BTreeSet::from(["M".to_string()]),
        ..ReviewedChanges::default()
    };
    assert_eq!(
        one_reviewed(
            simulated(BandLabel::Near, 10),
            simulated(BandLabel::Near, 9),
            &renamed
        ),
        Transition::Unchanged
    );
}

#[test]
fn leaving_scoring_is_judged_by_who_caused_it() {
    for cause in [
        UnscoredCause::RumocaTraceMissing,
        UnscoredCause::RumocaTraceError,
        UnscoredCause::TraceNonidentifiable,
        UnscoredCause::PolicyExcluded(TraceExceptionKind::ModelIssue),
    ] {
        assert_eq!(
            one(simulated(BandLabel::High, 10), unscored(cause)),
            Transition::Regressed(Regression::LeftScoring(cause)),
            "{cause:?}"
        );
    }
    assert!(matches!(
        one(
            simulated(BandLabel::High, 10),
            unscored(UnscoredCause::OmcFailed)
        ),
        Transition::Inconclusive(_)
    ));
    let excluded = ReviewedChanges {
        newly_excluded: BTreeSet::from(["M".to_string()]),
        ..ReviewedChanges::default()
    };
    assert_eq!(
        one_reviewed(
            simulated(BandLabel::High, 10),
            unscored(UnscoredCause::PolicyExcluded(
                TraceExceptionKind::ModelIssue
            )),
            &excluded
        ),
        Transition::Reviewed
    );
}

#[test]
fn a_newly_scored_model_is_progress_whatever_its_band() {
    // A previously excluded model that lands in deviation exposes a defect;
    // it is recorded, not counted against the old floor.
    assert_eq!(
        one(
            unscored(UnscoredCause::PolicyExcluded(
                TraceExceptionKind::ModelIssue
            )),
            simulated(BandLabel::Deviation, 85)
        ),
        Transition::Progressed
    );
}

#[test]
fn losing_certification_is_a_regression() {
    assert_eq!(
        one(decided_at(Some(1.0), true), measured_at(Some(1.0), false)),
        Transition::Regressed(Regression::Uncertified)
    );
}

/// A certified state measured on a shard of `speed` (`None`: no gauge).
fn certified_at(speed: Option<f64>) -> ModelState {
    let mut state = simulated(BandLabel::High, 10);
    state.stage_seconds.speed = speed;
    state
}

/// A model measured at shard speed `speed`, certified or not by that run, as
/// a run writes it: no decision recorded yet.
fn measured_at(speed: Option<f64>, certified: bool) -> ModelState {
    let mut state = certified_at(speed);
    state.certified = certified;
    state
}

/// A baseline record whose own run at `speed` decided its certification.
fn decided_at(speed: Option<f64>, certified: bool) -> ModelState {
    measured_at(speed, certified).decided_by_own_run()
}

fn carried(before: ModelState, after: ModelState) -> ModelState {
    let before = ModelStates::from([("M".to_string(), before)]);
    let after = ModelStates::from([("M".to_string(), after)]);
    carry_decisions(&before, &after).remove("M").unwrap()
}

/// A re-measurement's control is its flushed run, or why it has none, or
/// none at all when none was attempted; a recorded run wins over a reason.
#[test]
fn a_re_measurement_names_its_control_or_why_it_has_none() {
    use class_cost::FlushedControl;
    let flushed = FlushedControl {
        steps: 10,
        run_seconds: 2.0,
    };
    let mut remeasured = Remeasurement {
        stage: "Sim".to_string(),
        factor: 3.0,
        speed: None,
        control: None,
        control_missing: None,
    };
    assert_eq!(remeasured.control(), None);
    remeasured.control_missing = Some("the deadline passed".to_string());
    assert_eq!(remeasured.control(), Some(Err("the deadline passed")));
    remeasured.control = Some(flushed.clone());
    assert_eq!(remeasured.control(), Some(Ok(&flushed)));
}

// The hosted runner classes sit at about 1.0, 1.44 and 2.6 of the frame
// (rumoca's 3aeedb55 promotion certified SMEE_Rectifier and RoomCO2 at 2.55).

#[test]
fn a_run_within_the_frame_window_decides_and_one_outside_does_not() {
    for (speed, decides) in [
        (Some(1.0), true),
        (Some(1.25), true),
        (Some(0.8), true),
        (Some(1.26), false),
        (Some(0.79), false),
        (Some(1.44), false),
        (Some(2.6), false),
        (None, false),
    ] {
        assert_eq!(speed::in_certifying_frame(speed), decides, "{speed:?}");
    }
}

#[test]
fn a_certification_lost_off_the_frame_is_carried() {
    let (before, after) = (decided_at(Some(1.0), true), measured_at(Some(2.6), false));
    assert_eq!(one(before.clone(), after.clone()), Transition::Unchanged);
    let state = carried(before, after);
    assert!(state.certified);
    // The speed that decided it stays; the run's own speed is still recorded.
    assert_eq!(state.certified_at, Some(1.0));
    assert_eq!(state.stage_seconds.speed, Some(2.6));
}

#[test]
fn a_certification_gained_off_the_frame_is_carried_as_not_gained() {
    let (before, after) = (decided_at(Some(1.0), false), measured_at(Some(2.6), true));
    assert_eq!(one(before.clone(), after.clone()), Transition::Unchanged);
    let state = carried(before, after);
    assert!(!state.certified);
    assert_eq!(state.certified_at, Some(1.0));
}

#[test]
fn a_run_with_no_shard_speed_decides_no_certification() {
    let lost = carried(decided_at(Some(1.0), true), measured_at(None, false));
    assert!(lost.certified);
    let gained = carried(decided_at(Some(1.0), false), measured_at(None, true));
    assert!(!gained.certified);
    assert_eq!(
        one(decided_at(Some(1.0), true), measured_at(None, false)),
        Transition::Unchanged
    );
}

#[test]
fn a_certification_lost_in_the_frame_regresses_when_it_was_decided_in_the_frame() {
    let (before, after) = (decided_at(Some(1.0), true), measured_at(Some(0.98), false));
    assert_eq!(
        one(before.clone(), after.clone()),
        Transition::Regressed(Regression::Uncertified)
    );
    let state = carried(before, after);
    assert!(!state.certified);
    assert_eq!(state.certified_at, Some(0.98));
}

#[test]
fn a_certification_decided_off_the_frame_and_lost_in_it_is_a_correction() {
    // A baseline from before version 16 was decided by its own run.
    let (before, after) = (decided_at(Some(2.56), true), measured_at(Some(1.0), false));
    assert_eq!(one(before.clone(), after.clone()), Transition::Corrected);
    let states = |state: ModelState| ModelStates::from([("M".to_string(), state)]);
    let verdict = judge(
        &states(before.clone()),
        &states(after.clone()),
        &ReviewedChanges::default(),
        None,
        false,
    );
    assert!(verdict.regressions.is_empty(), "{:?}", verdict.regressions);
    assert!(
        verdict.improvements.is_empty(),
        "{:?}",
        verdict.improvements
    );
    assert_eq!(
        verdict.corrections,
        vec!["M: certification corrected (it was decided off the frame)"]
    );
    assert!(!carried(before, after).certified);
}

#[test]
fn a_carried_certification_keeps_the_speed_that_decided_it() {
    // Decided at 1.0, carried through a slow run, then lost at frame speed:
    // the deciding speed is still 1.0, so the loss is a regression.
    let decided = decided_at(Some(1.0), true);
    let through_slow_run = carried(decided, measured_at(Some(2.6), false));
    assert_eq!(through_slow_run.certified_at, Some(1.0));
    assert_eq!(
        one(through_slow_run, measured_at(Some(1.0), false)),
        Transition::Regressed(Regression::Uncertified)
    );
}

#[test]
fn a_re_measured_run_is_decided_at_the_speed_it_was_certified_at() {
    // The re-measurement's own speed is the shard-local one that set its
    // budget; certification used the shard speed in `stage_seconds`.
    let mut before = measured_at(Some(1.0), true);
    before.stage_seconds.remeasured = Some(Remeasurement {
        stage: "Sim".to_string(),
        factor: 2.5,
        speed: Some(2.5),
        control: None,
        control_missing: None,
    });
    let before = before.decided_by_own_run();
    assert_eq!(before.certified_at, Some(1.0));
    assert_eq!(
        one(before, measured_at(Some(1.0), false)),
        Transition::Regressed(Regression::Uncertified)
    );
}

#[test]
fn a_model_that_left_strict_high_is_not_carried() {
    let mut after = simulated(BandLabel::Near, 10);
    after.stage_seconds.speed = Some(2.6);
    let state = carried(decided_at(Some(1.0), true), after);
    assert!(!state.certified);
}

#[test]
fn an_untrusted_gauge_is_not_carried_and_stays_inconclusive() {
    let mut after = measured_at(None, false);
    after.stage_seconds.timing_inconclusive = Some("spread".to_string());
    let before = decided_at(Some(1.0), true);
    let state = carried(before.clone(), after);
    assert!(!state.certified);
    assert_eq!(
        one(before, state),
        Transition::Inconclusive("certification timing gauge inconclusive")
    );
}

#[test]
fn a_certification_gained_in_the_frame_is_decided_at_that_speed() {
    let state = carried(decided_at(Some(2.6), false), measured_at(Some(1.1), true));
    assert!(state.certified);
    assert_eq!(state.certified_at, Some(1.1));
}

#[test]
fn a_new_model_is_certified_only_by_a_run_in_the_frame() {
    let none = ModelStates::new();
    let after: ModelStates = [
        ("Slow".to_string(), measured_at(Some(2.6), true)),
        ("Frame".to_string(), measured_at(Some(1.0), true)),
    ]
    .into();
    let states = carry_decisions(&none, &after);
    assert!(!states["Slow"].certified);
    assert_eq!(states["Slow"].certified_at, None);
    assert!(states["Frame"].certified);
}

#[test]
fn a_target_that_disappears_needs_a_reviewed_removal() {
    let before = ModelStates::from([("Gone".to_string(), simulated(BandLabel::High, 3))]);
    let after = ModelStates::from([("New".to_string(), simulated(BandLabel::High, 3))]);
    let found = transitions(&before, &after, &ReviewedChanges::default());
    assert_eq!(
        found["Gone"],
        Transition::Regressed(Regression::LeftTargets)
    );
    assert_eq!(found["New"], Transition::New);
    assert_eq!(verdict(&found), Verdict::Fail);
    let removed = ReviewedChanges {
        removed_targets: BTreeSet::from(["Gone".to_string()]),
        ..ReviewedChanges::default()
    };
    assert_eq!(
        verdict(&transitions(&before, &after, &removed)),
        Verdict::Pass
    );
}

#[test]
fn the_verdict_fails_on_a_regression_and_holds_on_inconclusive() {
    let inconclusive = BTreeMap::from([
        ("A".to_string(), Transition::Progressed),
        ("B".to_string(), Transition::Inconclusive("watchdog kill")),
    ]);
    assert_eq!(verdict(&inconclusive), Verdict::Inconclusive);
    let mut failing = inconclusive.clone();
    failing.insert(
        "C".to_string(),
        Transition::Regressed(Regression::Uncertified),
    );
    assert_eq!(verdict(&failing), Verdict::Fail);
}

#[test]
fn model_states_keep_their_wire_form() {
    let state = simulated(BandLabel::High, 12);
    let json = serde_json::to_value(&state).unwrap();
    assert_eq!(json["stage"], "simulated");
    assert_eq!(
        serde_json::to_value(ModelStage::FailedAt(CompilePhase::ToDae)).unwrap(),
        serde_json::json!({ "failed_at": "to_dae" })
    );
    assert_eq!(json["trace"], serde_json::json!({ "scored": "high" }));
    assert_eq!(serde_json::from_value::<ModelState>(json).unwrap(), state);
    assert_eq!(
        serde_json::to_value(TraceState::Unscored(UnscoredCause::OmcFailed)).unwrap(),
        serde_json::json!({ "unscored": "omc_failed" })
    );
}

#[test]
fn the_stage_rank_follows_the_compile_phase_order() {
    // A parse failure is the earliest failure, not a lowering one.
    assert!(
        ModelStage::FailedAt(CompilePhase::Parse) < ModelStage::FailedAt(CompilePhase::Resolve)
    );
    assert!(ModelStage::FailedAt(CompilePhase::ToDae) < ModelStage::Compiled);
    for (rank, phase) in CompilePhase::ALL.into_iter().enumerate() {
        assert_eq!(compile_phase_rank(phase.as_str()), Some(rank));
        assert_eq!(failed_compile_phase(phase.as_str()), Ok(Some(phase)));
    }
    assert_eq!(
        compile_phase_rank(COMPILE_SUCCESS),
        Some(CompilePhase::ALL.len())
    );
    assert_eq!(failed_compile_phase(COMPILE_SUCCESS), Ok(None));
}

#[test]
fn an_unknown_compile_phase_is_refused() {
    for name in ["", "Lowering", "todae"] {
        assert!(failed_compile_phase(name).is_err(), "{name:?}");
        assert_eq!(compile_phase_rank(name), None, "{name:?}");
    }
}

#[test]
fn an_exclusion_that_changes_kind_needs_a_boundary() {
    let excluded = |kind| unscored(UnscoredCause::PolicyExcluded(kind));
    assert_eq!(
        one(
            excluded(TraceExceptionKind::ReferenceFailure),
            excluded(TraceExceptionKind::ComparatorLimitation)
        ),
        Transition::Regressed(Regression::ExclusionKindChanged {
            from: TraceExceptionKind::ReferenceFailure,
            to: TraceExceptionKind::ComparatorLimitation,
        })
    );
    assert_eq!(
        TraceExceptionKind::parse("comparator_limitation"),
        Some(TraceExceptionKind::ComparatorLimitation)
    );
    assert_eq!(TraceExceptionKind::parse("near_zero"), None);
}

#[test]
fn an_evidence_file_of_another_schema_is_refused() {
    let file = |version: u32| {
        serde_json::json!({
            "schema_version": version,
            "source_run": "ci-1",
            "source_commit": "abc",
            "caveats": [],
            "model_states": { "M": simulated(BandLabel::High, 3) },
        })
        .to_string()
    };
    let evidence = parse_evidence_states(&file(EVIDENCE_STATES_SCHEMA_VERSION)).unwrap();
    assert_eq!(evidence.model_states.len(), 1);
    let error = parse_evidence_states(&file(EVIDENCE_STATES_SCHEMA_VERSION + 1)).unwrap_err();
    assert!(error.contains("is not the supported"), "{error}");
}

#[test]
fn a_regression_reads_as_a_sentence() {
    assert_eq!(
        Regression::BandDropped {
            from: BandLabel::High,
            to: BandLabel::Deviation
        }
        .to_string(),
        "band dropped: high -> deviation"
    );
}

#[test]
fn the_continuous_floors_count_only_models_scored_on_both_sides() {
    let scored = |mass: f64, band| ModelState {
        trace_violation_mass: Some(mass),
        ..simulated(band, 10)
    };
    let before = ModelStates::from([
        ("Kept".to_string(), scored(1.0, BandLabel::High)),
        ("Hidden".to_string(), unscored(UnscoredCause::NotSimulated)),
    ]);
    // A newly scored model with a large mass does not move the floor.
    let after = ModelStates::from([
        ("Kept".to_string(), scored(1.0, BandLabel::High)),
        ("Hidden".to_string(), scored(7.5, BandLabel::Deviation)),
    ]);
    let floors = shared_floors(&before, &after);
    assert_eq!(floors.models, 1);
    assert!(
        floors.regressions().is_empty(),
        "{:?}",
        floors.regressions()
    );
    // An accuracy loss that stays inside the band is caught.
    let worse = ModelStates::from([("Kept".to_string(), scored(2.0, BandLabel::High))]);
    let regressions = shared_floors(&before, &worse).regressions();
    assert_eq!(regressions.len(), 1, "{regressions:?}");
    assert!(regressions[0].starts_with("trace violation mass over 1 models"));
}

/// The violation-mass floor counts a model's rise only when it is out of the
/// ranking band (`ranking`), as each model's error is ranked. A model whose
/// last digits moved between two full runs lowers no floor; the same model
/// 3% up does.
#[test]
fn a_model_moving_within_the_ranking_band_lowers_no_floor() {
    let scored = |mass: f64| ModelState {
        trace_violation_mass: Some(mass),
        ..simulated(BandLabel::Deviation, 85)
    };
    let side = |mass: f64| {
        ModelStates::from([
            ("Tanks".to_string(), scored(mass)),
            ("Other".to_string(), scored(0.25)),
        ])
    };
    let before = side(7.562470813274366);
    let regressions = shared_floors(&before, &side(7.562470833403613)).regressions();
    assert!(regressions.is_empty(), "{regressions:?}");

    let regressions = shared_floors(&before, &side(7.562470813274366 * 1.03)).regressions();
    assert_eq!(regressions.len(), 1, "{regressions:?}");
    assert!(regressions[0].starts_with("trace violation mass over 2 models"));
}

/// A model's violation mass is ranked against the mass it was last ranked
/// at, as its error is, so rises that each stay inside the band do not add
/// up: promoted run after run, the first 1.9% is carried and the second,
/// 3.8% over the anchor, lowers the floor.
#[test]
fn rises_inside_the_band_do_not_add_up_in_the_violation_mass() {
    let states = |mass: f64| {
        ModelStates::from([(
            "Tanks".to_string(),
            ModelState {
                trace_violation_mass: Some(mass),
                ..simulated(BandLabel::Deviation, 85)
            },
        )])
    };
    let mut mass = 7.5;
    let mut promoted = states(mass);
    let mut refused_at = None;
    for step in 1..=10 {
        mass *= 1.019;
        let run = states(mass);
        if !shared_floors(&promoted, &run).regressions().is_empty() {
            refused_at = Some(step);
            break;
        }
        // What a promotion of this run stores.
        promoted = carry_decisions(&promoted, &run);
    }
    assert_eq!(refused_at, Some(2));
}

#[test]
fn an_accuracy_loss_inside_the_band_shows_in_the_mean_channel_error() {
    let scored = |error: f64| ModelState {
        mean_channel_bounded_l1: Some(error),
        ..simulated(BandLabel::High, 10)
    };
    let before = ModelStates::from([("Tank".to_string(), scored(1.0e-3))]);
    let after = ModelStates::from([("Tank".to_string(), scored(2.3e-3))]);
    let floors = shared_floors(&before, &after);
    // Same band, zero violation mass: only the continuous measure moves.
    assert!(floors.regressions().is_empty());
    assert!(floors.accuracy_change().unwrap().contains("over 1 models"));
    assert_eq!(shared_floors(&before, &before).accuracy_change(), None);
}

#[test]
fn every_model_whose_error_rose_is_listed_even_when_the_sum_falls() {
    let scored = |error: f64| ModelState {
        mean_channel_bounded_l1: Some(error),
        ..simulated(BandLabel::High, 10)
    };
    let before = ModelStates::from([
        ("A".to_string(), scored(1.0e-3)),
        ("B".to_string(), scored(5.0e-3)),
    ]);
    // A gets worse, B gets much better: the sum falls, A must still be named.
    let after = ModelStates::from([
        ("A".to_string(), scored(1.5e-3)),
        ("B".to_string(), scored(1.0e-3)),
    ]);
    let floors = shared_floors(&before, &after);
    assert!(floors.mean_channel_bounded_l1.1 < floors.mean_channel_bounded_l1.0);
    let change = accuracy_change(&before, &after).expect("A rose");
    assert_eq!(
        change.rose,
        vec![ModelAccuracy {
            model: "A".to_string(),
            before: 1.0e-3,
            after: 1.5e-3
        }]
    );
    // A statement must be the measured list exactly.
    let mut stated = change.clone();
    stated.rose[0].after += f64::EPSILON;
    assert_ne!(stated, change);
    let unchanged = ModelStates::from([("A".to_string(), scored(1.0e-3))]);
    assert_eq!(accuracy_change(&unchanged, &unchanged), None);
}

#[test]
fn an_omc_change_excuses_only_what_depends_on_omc() {
    let cause = |cause| Regression::LeftScoring(cause);
    for excused in [
        Regression::BandDropped {
            from: BandLabel::High,
            to: BandLabel::Deviation,
        },
        Regression::ChannelsDropped { from: 2, to: 1 },
        Regression::Uncertified,
        cause(UnscoredCause::OmcFailed),
    ] {
        assert!(excused.depends_on_omc(), "{excused}");
    }
    for kept in [
        Regression::LeftTargets,
        Regression::StageDropped {
            from: ModelStage::Simulated,
            to: ModelStage::Compiled,
        },
        cause(UnscoredCause::RumocaTraceMissing),
        cause(UnscoredCause::RumocaTraceError),
        cause(UnscoredCause::TraceNonidentifiable),
        cause(UnscoredCause::PolicyExcluded(
            TraceExceptionKind::ReferenceFailure,
        )),
        Regression::ExclusionKindChanged {
            from: TraceExceptionKind::ReferenceFailure,
            to: TraceExceptionKind::ModelIssue,
        },
    ] {
        assert!(!kept.depends_on_omc(), "{kept}");
    }
    // Through judge: a rumoca trace error counts across an OMC change, a band
    // drop does not.
    let before = ModelStates::from([
        ("Band".to_string(), simulated(BandLabel::High, 2)),
        ("Trace".to_string(), simulated(BandLabel::High, 2)),
    ]);
    let after = ModelStates::from([
        ("Band".to_string(), simulated(BandLabel::Deviation, 2)),
        (
            "Trace".to_string(),
            unscored(UnscoredCause::RumocaTraceError),
        ),
    ]);
    let reviewed = ReviewedChanges::default();
    let across = judge(&before, &after, &reviewed, None, true);
    assert_eq!(across.regressions.len(), 1, "{:?}", across.regressions);
    assert!(across.regressions[0].starts_with("Trace: "));
    let within = judge(&before, &after, &reviewed, None, false);
    // Within one context both count (and the band drop also moves a floor).
    for model in ["Band: ", "Trace: "] {
        assert!(
            within
                .regressions
                .iter()
                .any(|line| line.starts_with(model)),
            "{:?}",
            within.regressions
        );
    }
}

#[test]
fn a_reviewed_removal_passes_and_the_same_removal_without_it_refuses() {
    let before = ModelStates::from([
        ("Kept".to_string(), simulated(BandLabel::High, 2)),
        ("Gone".to_string(), simulated(BandLabel::High, 2)),
    ]);
    let after = ModelStates::from([("Kept".to_string(), simulated(BandLabel::High, 2))]);
    let link = serde_json::json!({
        "to_quality_gate_version": 16,
        "reviewed_changes": { "removed_targets": ["Gone"] },
    });
    let other = serde_json::json!({ "to_quality_gate_version": 15 });
    let reviewed = ReviewedChanges::from_links(&[&link, &other]).unwrap();
    let verdict = judge(&before, &after, &reviewed, None, false);
    assert!(verdict.regressions.is_empty(), "{:?}", verdict.regressions);
    assert!(
        verdict.report.iter().any(|line| line.starts_with("Gone: ")),
        "{:?}",
        verdict.report
    );
    let unreviewed = ReviewedChanges::from_links(&[&other]).unwrap();
    let verdict = judge(&before, &after, &unreviewed, None, false);
    assert_eq!(
        verdict.regressions,
        vec!["Gone: left the sim targets without a reviewed removal".to_string()]
    );
    // A misspelled field is refused, not ignored.
    let typo = serde_json::json!({ "reviewed_changes": { "removed_target": ["Gone"] } });
    assert!(ReviewedChanges::from_links(&[&typo]).is_err());
}

#[test]
fn a_boundary_cannot_carry_stage_drops_and_the_checked_in_chain_has_none() {
    let link = serde_json::json!({
        "reviewed_changes": { "stage_drops": { "M": { "phase": "Sim", "cause": "#1" } } },
    });
    let error = ReviewedChanges::from_links(&[&link]).unwrap_err();
    assert!(
        error.contains(stage_drops::REVIEWED_STAGE_DROPS_FILE),
        "{error}"
    );
    // Every link of the checked-in chain reads, so none carries stage drops.
    let file: serde_json::Value = serde_json::from_str(include_str!(
        "../../rumoca-test-msl/tests/msl_tests/msl_reference_boundaries.json"
    ))
    .unwrap();
    let mut links = Vec::new();
    let mut link = file.get("chain");
    while let Some(boundary) = link {
        links.push(boundary);
        link = boundary.get("previous");
    }
    assert!(links.len() > 1);
    ReviewedChanges::from_links(&links).unwrap();
}

#[test]
fn the_standing_list_is_loaded_with_the_crossed_links() {
    let root = std::env::temp_dir().join(format!("msl-standing-drops-{}", std::process::id()));
    let path = root.join(stage_drops::REVIEWED_STAGE_DROPS_FILE);
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(
        &path,
        r##"{ "schema_version": 1, "stage_drops": { "M": { "phase": "Sim", "cause": "#1" } } }"##,
    )
    .unwrap();
    let link = serde_json::json!({ "reviewed_changes": { "removed_targets": ["Gone"] } });
    let loaded = ReviewedChanges::load(&[&link], &root).unwrap();
    assert!(loaded.removed_targets.contains("Gone"));
    assert_eq!(loaded.stage_drops["M"].phase, "Sim");
    // With nothing crossed, the standing list still applies.
    let alone = ReviewedChanges::load(&[], &root).unwrap();
    assert_eq!(alone.stage_drops.len(), 1);
    std::fs::write(
        &path,
        r##"{ "schema_version": 1, "stage_drops": { "M": { "phase": "Sim", "cause": "" } } }"##,
    )
    .unwrap();
    assert!(
        ReviewedChanges::load(&[], &root)
            .unwrap_err()
            .contains("no cause")
    );
    let _ = std::fs::remove_dir_all(&root);
}

#[test]
fn the_accuracy_statement_is_keyed_to_one_baseline_and_must_match_exactly() {
    let scored = |error: f64| ModelState {
        mean_channel_bounded_l1: Some(error),
        ..simulated(BandLabel::High, 10)
    };
    let before = ModelStates::from([("A".to_string(), scored(1.0e-3))]);
    let after = ModelStates::from([("A".to_string(), scored(1.5e-3))]);
    let reviewed = ReviewedChanges::default();
    let key = sha256_hex(b"baseline bytes");
    let measured = accuracy_change(&before, &after);
    let text = accuracy_statement(&key, measured.as_ref()).expect("A rose");
    // Generated, then read back against the same baseline: it passes.
    let stated = stated_accuracy(Some(text.as_bytes()), &key, None).unwrap();
    assert_eq!(stated, measured);
    let verdict = judge(&before, &after, &reviewed, stated.as_ref(), false);
    assert!(verdict.regressions.is_empty(), "{:?}", verdict.regressions);
    assert!(
        verdict
            .report
            .iter()
            .any(|line| line.contains("A 1e-3 -> 1.5e-3"))
    );
    // Unstated: refused.
    let verdict = judge(&before, &after, &reviewed, None, false);
    assert_eq!(verdict.regressions.len(), 1, "{:?}", verdict.regressions);
    // Keyed to another baseline: refused as stale.
    let stale = stated_accuracy(Some(text.as_bytes()), &sha256_hex(b"promoted since"), None);
    assert!(stale.unwrap_err().starts_with("stale accuracy statement"));
    // Stated with no rise measured: refused.
    let verdict = judge(&before, &before, &reviewed, stated.as_ref(), false);
    assert_eq!(verdict.regressions.len(), 1, "{:?}", verdict.regressions);
    // No rise: no file to generate; an empty file or another schema is refused.
    assert_eq!(accuracy_statement(&key, None), None);
    let empty = format!(r#"{{"schema_version":1,"baseline_sha256":"{key}","rose":[]}}"#);
    assert!(stated_accuracy(Some(empty.as_bytes()), &key, None).is_err());
    let other = text.replace("\"schema_version\": 1", "\"schema_version\": 2");
    assert!(stated_accuracy(Some(other.as_bytes()), &key, None).is_err());
    assert_eq!(stated_accuracy(None, &key, None), Ok(None));
}

/// A promotion absorbs the statement its run carried: against the promoted
/// baseline, a statement keyed to the one before states nothing more, as long
/// as each row agrees with the baseline. A key the baseline did not absorb is
/// still stale, and a row the baseline contradicts is refused.
#[test]
fn a_statement_the_promoted_baseline_absorbed_states_no_change() {
    let scored = |error: f64| ModelState {
        mean_channel_bounded_l1: Some(error),
        ..simulated(BandLabel::High, 10)
    };
    let before = ModelStates::from([("A".to_string(), scored(1.0e-3))]);
    let after = ModelStates::from([("A".to_string(), scored(1.5e-3))]);
    let old_key = sha256_hex(b"released baseline");
    let text =
        accuracy_statement(&old_key, accuracy_change(&before, &after).as_ref()).expect("A rose");
    let promoted_key = sha256_hex(b"promoted from the run that carried it");
    let absorbed = |states| AbsorbedStatement {
        baseline_sha256: &old_key,
        states,
    };
    // The promoted baseline holds the run's own values: superseded, no change.
    assert_eq!(
        stated_accuracy(Some(text.as_bytes()), &promoted_key, Some(absorbed(&after))),
        Ok(None)
    );
    // A later promotion in which A improved still absorbed it.
    let improved = ModelStates::from([("A".to_string(), scored(1.2e-3))]);
    assert_eq!(
        stated_accuracy(
            Some(text.as_bytes()),
            &promoted_key,
            Some(absorbed(&improved))
        ),
        Ok(None)
    );
    // A row the baseline contradicts (A worse there, or not scored) is refused.
    let worse = ModelStates::from([("A".to_string(), scored(2.0e-3))]);
    let error =
        stated_accuracy(Some(text.as_bytes()), &promoted_key, Some(absorbed(&worse))).unwrap_err();
    assert!(
        error.contains("row A") && error.contains("disagrees"),
        "{error}"
    );
    let unscored = ModelStates::from([(
        "A".to_string(),
        ModelState {
            mean_channel_bounded_l1: None,
            ..simulated(BandLabel::High, 10)
        },
    )]);
    assert!(
        stated_accuracy(
            Some(text.as_bytes()),
            &promoted_key,
            Some(absorbed(&unscored))
        )
        .is_err()
    );
    let empty = ModelStates::new();
    assert!(stated_accuracy(Some(text.as_bytes()), &promoted_key, Some(absorbed(&empty))).is_err());
    // A baseline that absorbed another statement does not excuse this one.
    let other = AbsorbedStatement {
        baseline_sha256: &promoted_key,
        states: &after,
    };
    let stale = stated_accuracy(
        Some(text.as_bytes()),
        &sha256_hex(b"promoted again"),
        Some(other),
    );
    assert!(stale.unwrap_err().starts_with("stale accuracy statement"));
    // Keyed to the baseline itself, the statement is read as before.
    assert_eq!(
        stated_accuracy(Some(text.as_bytes()), &old_key, Some(absorbed(&after))),
        Ok(accuracy_change(&before, &after))
    );
    assert_eq!(
        statement_baseline_key(Some(text.as_bytes())),
        Ok(Some(old_key.clone()))
    );
    assert_eq!(statement_baseline_key(None), Ok(None));
}

#[test]
fn losing_certification_on_an_untrusted_gauge_is_inconclusive_not_a_regression() {
    let certified = simulated(BandLabel::High, 2);
    let mut untrusted = ModelState {
        certified: false,
        ..simulated(BandLabel::High, 2)
    };
    untrusted.stage_seconds.timing_inconclusive = Some("fewer than 30".to_string());
    assert_eq!(
        one(certified.clone(), untrusted),
        Transition::Inconclusive("certification timing gauge inconclusive")
    );
    // Both measured at frame speed: the loss is decided, and decided in the frame.
    let mut certified = certified;
    certified.stage_seconds.speed = Some(1.0);
    let certified = certified.decided_by_own_run();
    let mut measured = ModelState {
        certified: false,
        ..simulated(BandLabel::High, 2)
    };
    measured.stage_seconds.speed = Some(1.0);
    assert_eq!(
        one(certified, measured),
        Transition::Regressed(Regression::Uncertified)
    );
}

#[test]
fn a_kill_is_inconclusive_until_re_measured_and_final_after() {
    let simulated_before = simulated(BandLabel::High, 2);
    let mut killed = failed(ModelStage::Initialized, "sim_timeout");
    killed.stage_seconds.timeout_phase = Some("Sim".to_string());
    assert_eq!(
        one(simulated_before.clone(), killed.clone()),
        Transition::Inconclusive("watchdog kill")
    );
    // Killed again with the stage's budget raised on the same runner.
    killed.stage_seconds.remeasured = Some(Remeasurement {
        stage: "Sim".to_string(),
        factor: 2.46,
        speed: Some(2.46),
        control: None,
        control_missing: None,
    });
    assert_eq!(
        one(simulated_before.clone(), killed.clone()),
        Transition::Regressed(Regression::StageDropped {
            from: ModelStage::Simulated,
            to: ModelStage::Initialized,
        })
    );
    // Re-measured, but on a runner whose speed could not be trusted: the
    // re-measurement cannot conclude.
    killed.stage_seconds.timing_inconclusive = Some("fewer than 30".to_string());
    assert_eq!(
        one(simulated_before, killed),
        Transition::Inconclusive("watchdog kill")
    );
}

#[test]
fn a_reviewed_stage_drop_excuses_only_a_final_kill_of_that_model_in_that_stage() {
    let before = simulated(BandLabel::High, 2);
    let mut killed = failed(ModelStage::Initialized, "sim_timeout");
    killed.stage_seconds.timeout_phase = Some("Sim".to_string());
    killed.stage_seconds.remeasured = Some(Remeasurement {
        stage: "Sim".to_string(),
        factor: 3.0,
        speed: Some(1.0),
        control: None,
        control_missing: None,
    });
    let mut reviewed = ReviewedChanges::default();
    reviewed.stage_drops.insert(
        "M".to_string(),
        ReviewedStageDrop {
            phase: "Sim".to_string(),
            cause: "a known slowdown with an owned fix".to_string(),
            runner_class: false,
        },
    );
    let judged = |before: &ModelState, after: &ModelState| {
        transitions(
            &BTreeMap::from([("M".to_string(), before.clone())]),
            &BTreeMap::from([("M".to_string(), after.clone())]),
            &reviewed,
        )
        .remove("M")
        .unwrap()
    };
    // The reviewed model's final kill is accepted.
    assert_eq!(judged(&before, &killed), Transition::Reviewed);
    // A drop that is not a watchdog kill still fails, reviewed or not.
    let crashed = failed(ModelStage::Initialized, "sim_failed");
    assert_eq!(
        judged(&before, &crashed),
        Transition::Regressed(Regression::StageDropped {
            from: ModelStage::Simulated,
            to: ModelStage::Initialized,
        })
    );
    // A kill not yet re-measured stays inconclusive.
    let mut unmeasured = killed.clone();
    unmeasured.stage_seconds.remeasured = None;
    assert_eq!(
        judged(&before, &unmeasured),
        Transition::Inconclusive("watchdog kill")
    );
    // A final kill of the reviewed model in another stage is not covered.
    let mut elsewhere = failed(ModelStage::Compiled, "ic_timeout");
    elsewhere.stage_seconds.timeout_phase = Some("IC".to_string());
    elsewhere.stage_seconds.remeasured = Some(Remeasurement {
        stage: "IC".to_string(),
        factor: 3.0,
        speed: Some(1.0),
        control: None,
        control_missing: None,
    });
    assert_eq!(
        judged(&before, &elsewhere),
        Transition::Regressed(Regression::StageDropped {
            from: ModelStage::Simulated,
            to: ModelStage::Compiled,
        })
    );
    // Another model's final kill is not covered by this entry.
    let other = transitions(
        &BTreeMap::from([("N".to_string(), before.clone())]),
        &BTreeMap::from([("N".to_string(), killed.clone())]),
        &reviewed,
    );
    assert!(matches!(other["N"], Transition::Regressed(_)));
}

fn re_measured_sim(factor: f64) -> Remeasurement {
    Remeasurement {
        stage: "Sim".to_string(),
        factor,
        speed: Some(1.0),
        control: None,
        control_missing: None,
    }
}

/// Main 9e020e4b2's MSL gate: LightningSegmentedTransmissionLine's promoted
/// state records the stage of its killed run (Initialized) beside the
/// strict-high trace its 3x Sim re-measurement scored. A slow runner killed
/// its Sim again, and the gate called it 'left scoring: NotSimulated' without
/// asking whether the kill was final. It is a Sim kill like any other.
#[test]
fn a_sim_kill_of_a_model_scored_only_on_a_re_measured_sim_is_judged_as_a_kill() {
    let mut held = simulated(BandLabel::High, 449);
    held.stage = ModelStage::Initialized;
    held.stage_seconds.timeout_phase = Some("Sim".to_string());
    held.stage_seconds.remeasured = Some(re_measured_sim(3.0));
    assert_eq!(held.completed_stage(), ModelStage::Simulated);
    let mut killed = failed(ModelStage::Initialized, "sim_timeout");
    killed.stage_seconds.timeout_phase = Some("Sim".to_string());
    // Not yet re-measured: inconclusive, the merge re-measures it.
    assert_eq!(
        one(held.clone(), killed.clone()),
        Transition::Inconclusive("watchdog kill")
    );
    // Killed again at 3x: a final drop from the Sim it completed before.
    killed.stage_seconds.remeasured = Some(re_measured_sim(3.0));
    assert_eq!(
        one(held.clone(), killed.clone()),
        Transition::Regressed(Regression::StageDropped {
            from: ModelStage::Simulated,
            to: ModelStage::Initialized,
        })
    );
    // A reviewed drop of its Sim stage excuses that final kill.
    let mut reviewed = ReviewedChanges::default();
    reviewed.stage_drops.insert(
        "M".to_string(),
        ReviewedStageDrop {
            phase: "Sim".to_string(),
            cause: "subnormal cost on one runner class".to_string(),
            runner_class: true,
        },
    );
    assert_eq!(
        one_reviewed(held.clone(), killed, &reviewed),
        Transition::Reviewed
    );
    // Without a kill there is nothing to re-measure: the lost trace is judged.
    assert_eq!(
        one(held, failed(ModelStage::Initialized, "sim_failed")),
        Transition::Regressed(Regression::LeftScoring(UnscoredCause::NotSimulated))
    );
}

/// The completed stage reads past the recorded one only for a scored trace.
#[test]
fn only_a_scored_trace_shows_a_completed_simulation() {
    let mut held = simulated(BandLabel::Near, 3);
    held.stage = ModelStage::Initialized;
    assert_eq!(held.completed_stage(), ModelStage::Simulated);
    let never = failed(ModelStage::Initialized, "sim_timeout");
    assert_eq!(never.completed_stage(), ModelStage::Initialized);
    assert_eq!(
        simulated(BandLabel::High, 2).completed_stage(),
        ModelStage::Simulated
    );
}

#[test]
fn a_reviewed_stage_drop_is_stale_once_its_model_runs_well_inside_the_budget() {
    let mut reviewed = ReviewedChanges::default();
    let entry = |phase: &str| ReviewedStageDrop {
        phase: phase.to_string(),
        cause: "a known slowdown with an owned fix".to_string(),
        runner_class: false,
    };
    reviewed.stage_drops.insert("M".to_string(), entry("Sim"));
    let completed = |run: f64, speed: Option<f64>| {
        let mut state = simulated(BandLabel::High, 2);
        state.stage_seconds.run = Some(run);
        state.stage_seconds.speed = speed;
        BTreeMap::from([("M".to_string(), state)])
    };
    let stale = |after: &ModelStates| stale_stage_drops(&reviewed, after, 45.0, 0.5);
    // Fixed: the Sim stage used 0.2 of its budget (18 s at speed 2.0 is 9 s).
    let fixed = stale(&completed(18.0, Some(2.0)));
    assert_eq!(fixed.len(), 1);
    assert!(fixed[0].contains("delete the entry"), "{fixed:?}");
    // Still near the budget (0.89): it may flip back over, so the entry stays.
    assert!(stale(&completed(40.0, Some(1.0))).is_empty());
    // Killed again, or not timed in the frame: nothing to judge.
    let mut killed = completed(10.0, Some(1.0));
    killed.get_mut("M").unwrap().stage_seconds.timeout_phase = Some("Sim".to_string());
    assert!(stale(&killed).is_empty());
    assert!(stale(&completed(10.0, None)).is_empty());
    // An entry for another stage is not judged by the Sim budget.
    reviewed.stage_drops.insert("M".to_string(), entry("IC"));
    assert!(stale_stage_drops(&reviewed, &completed(10.0, Some(1.0)), 45.0, 0.5).is_empty());
    // An outcome that depends on the runner's CPU class: the run that used 0.2
    // of its budget ran on the class that completes, and says nothing about
    // the class that is killed, so the entry is not stale.
    reviewed.stage_drops.insert(
        "M".to_string(),
        ReviewedStageDrop {
            runner_class: true,
            ..entry("Sim")
        },
    );
    assert!(stale_stage_drops(&reviewed, &completed(18.0, Some(2.0)), 45.0, 0.5).is_empty());
}

/// A model whose Sim completed only on its re-measurement, now completing it on
/// time, has gained no stage: it is unchanged, not progressed. A real stage gain
/// is still progress.
#[test]
fn completing_an_already_completed_sim_on_time_is_not_progress() {
    let mut held = simulated(BandLabel::High, 449);
    held.stage = ModelStage::Initialized;
    held.stage_seconds.timeout_phase = Some("Sim".to_string());
    held.stage_seconds.remeasured = Some(re_measured_sim(3.0));
    let on_time = simulated(BandLabel::High, 449);
    assert_eq!(one(held, on_time), Transition::Unchanged);
    assert_eq!(
        one(
            failed(ModelStage::Compiled, "ic_failed"),
            failed(ModelStage::Initialized, "sim_failed")
        ),
        Transition::Progressed
    );
}
