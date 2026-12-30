// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::*;
use std::collections::BTreeMap;

#[test]
fn uniform_carry_is_a_distinct_plan_with_the_same_cases() -> Result<()> {
    use super::super::{Args, Plan};

    let mut settings = Args::default();
    let legacy = Plan::new(&settings)?;
    let old = serde_json::to_value(&legacy)?;
    assert!(old.get("carry_resets").is_none());
    assert_eq!(serde_json::from_value::<Plan>(old)?, legacy);

    let mut matched = legacy.clone();
    matched.uniform_carry(&mut settings);
    assert_eq!(matched.cases, legacy.cases);
    assert_ne!(matched, legacy);
    assert_eq!(Plan::new(&settings)?, matched);
    let value = serde_json::to_value(&matched)?;
    assert_eq!(value["carry_resets"], "uniform-valid-frames");
    assert_eq!(serde_json::from_value::<Plan>(value)?, matched);
    Ok(())
}

#[test]
fn nominal_quality_preserves_threshold_crossing_and_final_score() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let raw = serde_json::json!({
        "protocol": {
            "name": "hoi_box_nominal", "seed": 1, "envs": 256, "physics": "engine",
            "solver_iterations": 5, "precision": "fp32", "starts": "clip_starts", "reset_noise": true
        },
        "results": {
            "100": {"success": 0.9375, "no_fall": 1.0, "return": 0.9,
                    "object_err": 0.1, "ori_max_deg": 10.0, "wall_s": 20.0},
            "200": {"success": 0.75, "no_fall": 1.0, "return": 0.8,
                    "object_err": 0.03, "ori_max_deg": 15.0, "wall_s": 41.0}
        }
    });
    let file = dir.path().join(EVAL);
    fs::write(&file, serde_json::to_vec(&raw)?)?;
    let (seconds, scores) = quality::reference(dir.path(), 200)?;
    let q = scores.summary()?;
    assert_eq!(scores.0.len(), 2);
    assert_eq!(scores.0[&100].wall_s, 20.0);
    assert_eq!(seconds, 41.0);
    assert_eq!(q["first_90_update"], 100.0);
    assert_eq!(q["time_to_90_s"], 20.0);
    assert_eq!(q["success_fraction"], 0.75);
    assert_eq!(q["translation_mm"], 30.0);
    assert!(quality::reference(dir.path(), 300).is_err());
    let mut skipped = raw.clone();
    skipped["results"].as_object_mut().unwrap().remove("100");
    fs::write(&file, serde_json::to_vec(&skipped)?)?;
    assert!(quality::reference(dir.path(), 200).is_err());
    let mut reordered = raw.clone();
    reordered["results"]["200"]["wall_s"] = 19.0.into();
    fs::write(&file, serde_json::to_vec(&reordered)?)?;
    assert!(quality::reference(dir.path(), 200).is_err());
    let mut drift = raw;
    drift["protocol"]["seed"] = 5.into();
    fs::write(file, serde_json::to_vec(&drift)?)?;
    assert!(quality::reference(dir.path(), 200).is_err());
    Ok(())
}

#[test]
fn score_native_validates_count_and_ema_identity() -> Result<()> {
    let actors = BTreeMap::from([(100, PathBuf::from("/path with space/ema-0100.f32"))]);
    let log = concat!(
        "reference report\nweights\tsuccess\tupright\treturn\tmean_error_m\tmean_peak_deg\n",
        "/path with space/ema-0100.f32\t128\t256\t0.98\t0.031\t13.0\n",
    );
    let scores = quality::native(log, &actors, |_| Ok(3.0))?.summary()?;
    assert_eq!(scores["success_fraction"], 0.5);
    assert_eq!(scores["upright_fraction"], 1.0);
    assert!(!scores.contains_key("first_90_update"));
    assert!(!scores.contains_key("time_to_90_s"));
    for bad in ["257", "bad"] {
        assert!(quality::native(&log.replace("128", bad), &actors, |_| Ok(3.0)).is_err());
    }
    assert!(quality::native(&log.replace("0.98", "NaN"), &actors, |_| Ok(3.0)).is_err());
    assert!(quality::native(&log.replace("0100", "0200"), &actors, |_| Ok(3.0)).is_err());
    assert!(quality::native(&log.repeat(2), &actors, |_| Ok(3.0)).is_err());
    Ok(())
}
