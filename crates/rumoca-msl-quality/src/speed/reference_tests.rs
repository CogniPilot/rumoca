//! The readers of a reference file's calibration timings and of the frame a
//! baseline stores.

use super::*;
use serde_json::json;

/// The pinned calibration set, each timed at `wall` seconds on `shard`.
fn pinned(shard: u32, wall: f64) -> Vec<OmcTiming> {
    CALIBRATION_MODELS
        .iter()
        .map(|model| OmcTiming {
            shard,
            model: (*model).to_string(),
            wall_seconds: wall,
            fresh: true,
        })
        .collect()
}

/// A calibration section whose models ran with `status` in `wall` seconds.
fn section(models: &[(&str, &str, Option<f64>)]) -> Value {
    let models: serde_json::Map<String, Value> = models
        .iter()
        .map(|(model, status, wall)| {
            let mut entry = json!({ "status": status });
            if let Some(wall) = wall {
                entry["omc_wall_seconds"] = json!(wall);
            }
            ((*model).to_string(), entry)
        })
        .collect();
    json!({ "models": models })
}

fn timing(shard: u32, model: &str, wall_seconds: f64, fresh: bool) -> OmcTiming {
    OmcTiming {
        shard,
        model: model.to_string(),
        wall_seconds,
        fresh,
    }
}

/// A merged file's timings come from each shard's section, fresh as that
/// section says, and only successful runs with a wall time count.
#[test]
fn a_merged_reference_reads_every_shards_successful_timings() {
    let mut fresh = section(&[
        ("A", "success", Some(1.5)),
        ("B", "error", Some(9.0)),
        ("C", "success", None),
    ]);
    fresh["fresh"] = json!(true);
    let cached = section(&[("A", "success", Some(3.0))]);
    let reference = json!({
        "calibration_by_shard": {
            "1": fresh,
            "2": cached,
            "not-a-shard": section(&[("A", "success", Some(7.0))]),
        },
        "calibration_timings": section(&[("Own", "success", Some(5.0))]),
    });
    assert_eq!(
        calibration_timings(&reference),
        [timing(1, "A", 1.5, true), timing(2, "A", 3.0, false)]
    );
}

/// An unsharded run's own section is shard 0, fresh exactly when it was timed
/// in this file's own run.
#[test]
fn an_unsharded_reference_reads_its_own_section_as_shard_zero() {
    let run = json!({ "run_id": "42", "attempt": 1 });
    let mut own = section(&[("A", "success", Some(2.0))]);
    own["context"] = json!({ "run": run });
    let this_run = json!({ "calibration_timings": own, "timing_run": run });
    assert_eq!(calibration_timings(&this_run), [timing(0, "A", 2.0, true)]);
    let other_run = json!({
        "calibration_timings": this_run["calibration_timings"].clone(),
        "timing_run": { "run_id": "41", "attempt": 1 },
    });
    assert_eq!(
        calibration_timings(&other_run),
        [timing(0, "A", 2.0, false)]
    );
    assert!(calibration_timings(&json!({ "calibration_timings": null })).is_empty());
    assert!(calibration_timings(&json!({})).is_empty());
}

/// The run a timing was taken in: a model entry's timing context first, then
/// a calibration section's context, and null when neither names one.
#[test]
fn a_timings_run_is_read_from_its_context() {
    let run = json!({ "run_id": "7" });
    assert_eq!(
        timing_run_of(&json!({ "omc_timing_context": { "run": run }, "context": { "run": 1 } })),
        run
    );
    assert_eq!(timing_run_of(&json!({ "context": { "run": run } })), run);
    assert_eq!(timing_run_of(&json!({ "context": {} })), Value::Null);
    assert_eq!(timing_run_of(&json!({})), Value::Null);
}

/// A baseline that stores its frame is judged in it, which must be the pinned
/// set; a stored frame of the wrong shape is refused with its field named.
#[test]
fn a_stored_frame_is_the_frame_and_must_be_the_pinned_set() {
    let references = bootstrap_references(&pinned(1, 2.0)).expect("pinned frame");
    let baseline = json!({
        "quality_gate_version": FRAME_GATE_VERSION,
        "omc_calibration_references": references,
    });
    assert_eq!(
        frame_references(&baseline, &pinned(2, 4.0)),
        Ok(Ok(references.clone()))
    );

    let mut short = references;
    short.remove(CALIBRATION_MODELS[0]);
    let unpinned = json!({ "omc_calibration_references": short });
    assert!(
        frame_references(&unpinned, &[])
            .unwrap_err()
            .contains("1 missing")
    );

    let malformed = json!({ "omc_calibration_references": ["not", "a", "map"] });
    assert!(
        frame_references(&malformed, &[])
            .unwrap_err()
            .starts_with("omc_calibration_references: ")
    );
}

/// Without a stored frame, only a baseline from before the frame's gate
/// version lets this run set one; a later baseline, or one without a version,
/// is refused.
#[test]
fn only_a_baseline_from_before_the_frame_lets_a_run_set_it() {
    let timings = pinned(1, 2.0);
    let old = json!({ "quality_gate_version": FRAME_GATE_VERSION - 1 });
    assert_eq!(
        frame_references(&old, &timings),
        Ok(bootstrap_references(&timings))
    );
    assert!(matches!(frame_references(&old, &[]), Ok(Err(_))));

    let current = json!({ "quality_gate_version": FRAME_GATE_VERSION });
    assert!(
        frame_references(&current, &timings)
            .unwrap_err()
            .contains("must carry its frame")
    );
    assert!(
        frame_references(&json!({}), &timings)
            .unwrap_err()
            .contains("no quality_gate_version")
    );
}

/// Each OMC model's shard is read from its entry; an unsharded entry, or a
/// shard that is not a `u32`, is shard 0.
#[test]
fn each_reference_models_shard_is_read_from_its_entry() {
    let reference = json!({ "models": {
        "Sharded": { "shard": 3 },
        "Unsharded": {},
        "Named": { "shard": "3" },
        "Huge": { "shard": u64::from(u32::MAX) + 1 },
    }});
    let shards = model_shards(&reference);
    let expected = [("Huge", 0), ("Named", 0), ("Sharded", 3), ("Unsharded", 0)]
        .into_iter()
        .map(|(model, shard)| (model.to_string(), shard))
        .collect::<BTreeMap<_, _>>();
    assert_eq!(shards, expected);
    assert!(model_shards(&json!({})).is_empty());
}

/// The promoted baseline fixes the frame, unless it carries no references
/// while the gate's own baseline does; with neither carrying them, the
/// promoted one decides how this run sets the frame.
#[test]
fn the_frame_comes_from_whichever_baseline_carries_it_preferring_the_promoted() {
    let carries = |name: &str| json!({ "name": name, "omc_calibration_references": {} });
    let bare = |name: &str| json!({ "name": name });
    let pick =
        |promoted: Option<&Value>, own: &Value| frame_baseline(promoted, own)["name"].clone();

    assert_eq!(
        pick(Some(&carries("promoted")), &carries("own")),
        "promoted"
    );
    assert_eq!(pick(Some(&carries("promoted")), &bare("own")), "promoted");
    assert_eq!(pick(Some(&bare("promoted")), &carries("own")), "own");
    assert_eq!(pick(Some(&bare("promoted")), &bare("own")), "promoted");
    assert_eq!(pick(None, &bare("own")), "own");
}

/// Rule B's frame is the chosen baseline's stored references, with this run's
/// gauge against them; a frame the run cannot set is an inconclusive inner
/// error, and a baseline that lost its frame is refused outright.
#[test]
fn a_shard_speed_frame_gauges_this_run_against_the_chosen_baselines_references() {
    let references = bootstrap_references(&pinned(1, 3.0)).expect("pinned frame");
    let calibration: serde_json::Map<String, Value> = CALIBRATION_MODELS
        .iter()
        .map(|model| {
            let timing = json!({ "status": "success", "omc_wall_seconds": 6.0 });
            ((*model).to_string(), timing)
        })
        .collect();
    let reference = json!({
        "calibration_by_shard": { "2": { "fresh": true, "models": calibration } },
    });
    let promoted = json!({ "omc_calibration_references": references });
    let own = json!({ "quality_gate_version": FRAME_GATE_VERSION });

    let (frame, gauge) = shard_speed_frame(&reference, &own, Some(&promoted))
        .expect("the promoted baseline carries the frame")
        .expect("the frame is set");
    assert_eq!(frame, references);
    assert_eq!(gauge.speed_for("Judged", 2), Ok(2.0));

    let error = shard_speed_frame(&reference, &own, None).unwrap_err();
    assert!(error.contains("must carry its frame"), "{error}");

    let old = json!({ "quality_gate_version": FRAME_GATE_VERSION - 1 });
    let unset = shard_speed_frame(&json!({}), &old, None).expect("an old baseline is read");
    let why = unset.map(|_| ()).unwrap_err();
    assert!(why.contains("no calibration timings"), "{why}");
}
