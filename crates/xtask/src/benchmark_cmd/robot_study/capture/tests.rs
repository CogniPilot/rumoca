// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::*;
use crate::benchmark_cmd::robot_study::{
    Scale,
    curve::{Curve, Point},
};

fn fixture() -> (Plan, Case, Vec<Sample>) {
    let args = Args {
        robot: vec![Robot::G1],
        method: vec![Method::NablaPo],
        scale: Some(Scale::Batch),
        smoke: true,
        ..Args::default()
    };
    let plan = Plan::new(&args).unwrap();
    let case = plan.cases[0].clone();
    let curve = Curve(BTreeMap::from([(
        3,
        Point {
            wall_s: 10.,
            success: 0.5,
            no_fall: 1.0,
            tracking_return: 0.8,
            object_err: 0.05,
            ori_max_deg: 18.,
        },
    )]));
    let sample = Sample {
        engine: case.engines[0],
        seed: case.seeds[0],
        block: "full".into(),
        transitions: 2560 * 3 * 64,
        seconds: 10.,
        evidence: "training.tsv".into(),
        quality: curve.summary().unwrap(),
        curve,
    };
    (plan, case, vec![sample])
}

#[test]
fn rejects_missing_duplicate_swapped_or_partial_updates() {
    let (plan, case, rows) = fixture();
    let s = &rows[0];
    assert!(validate(&case, &plan, &rows).is_ok());
    assert!(validate(&case, &plan, &[]).is_err());
    assert!(
        validate(
            &case,
            &Plan {
                smoke: false,
                ..plan.clone()
            },
            &rows
        )
        .is_err()
    );
    assert!(validate(&case, &plan, &[s.clone(), s.clone()]).is_err());
    for bad in [
        Sample {
            curve: Default::default(),
            quality: BTreeMap::new(),
            ..s.clone()
        },
        Sample {
            seconds: 9.,
            ..s.clone()
        },
        Sample {
            seed: 99,
            ..s.clone()
        },
        Sample {
            engine: Engine::Warp,
            ..s.clone()
        },
        Sample {
            block: "nabla-first".into(),
            ..s.clone()
        },
        Sample {
            transitions: s.transitions - 1,
            ..s.clone()
        },
        Sample {
            evidence: "../outside".into(),
            ..s.clone()
        },
        Sample {
            seconds: f64::INFINITY,
            ..s.clone()
        },
        Sample {
            seconds: 0.,
            ..s.clone()
        },
        Sample {
            quality: BTreeMap::from([("reward".into(), f64::NAN)]),
            ..s.clone()
        },
    ] {
        assert!(validate(&case, &plan, &[bad]).is_err());
    }
}

#[test]
fn crossover_needs_both_orders_for_every_seed_and_engine() {
    let args = Args {
        method: vec![Method::Ppo],
        robot: vec![Robot::Microduck],
        scale: Some(Scale::One),
        ..Args::default()
    };
    let plan = Plan::new(&args).unwrap();
    let case = plan.cases[0].clone();
    let mut samples = Vec::new();
    for &seed in &case.seeds {
        for &engine in &case.engines {
            for order in ["rumoca-first", "warp-first"] {
                samples.push(Sample {
                    engine,
                    seed,
                    block: order.into(),
                    transitions: 6,
                    seconds: 0.25,
                    evidence: "trial.tsv".into(),
                    quality: BTreeMap::new(),
                    curve: Default::default(),
                });
            }
        }
    }
    validate(&case, &plan, &samples).unwrap();
    samples.last_mut().unwrap().block = "rumoca-first".into();
    assert!(validate(&case, &plan, &samples).is_err());
    samples.pop();
    assert!(validate(&case, &plan, &samples).is_err());
}

#[test]
fn resume_and_report_detect_corrupted_measurements() -> Result<()> {
    let tmp = tempfile::tempdir()?;
    let dir = tmp.path();
    let (plan, case, samples) = fixture();
    let path = dir.join(&samples[0].evidence);
    fs::write(&path, b"timings")?;
    let record = Recorded {
        files: BTreeMap::from([(samples[0].evidence.clone(), hash(&path)?)]),
        case: case.clone(),
        samples,
    };
    write_checked(dir, "cell", &record)?;
    assert_eq!(read(dir, &case, &plan)?.samples.len(), 1);
    fs::remove_file(&path)?;
    let missing = read(dir, &case, &plan).unwrap_err();
    assert!(missing.to_string().contains(&path.display().to_string()));
    fs::write(&path, b"other timing")?;
    let changed = read(dir, &case, &plan).unwrap_err();
    assert!(changed.to_string().contains(&path.display().to_string()));
    fs::write(&path, b"timings")?;
    let mut different = case.clone();
    different.seeds[0] += 1;
    assert!(read(dir, &different, &plan).is_err());
    fs::write(dir.join("cell.json"), b"{}")?;
    assert!(read(dir, &case, &plan).is_err());
    Ok(())
}

#[test]
fn report_requires_every_cell_and_a_complete_plan() -> Result<()> {
    let tmp = tempfile::tempdir()?;
    let dir = tmp.path();
    let data = Manifest {
        format: FORMAT,
        started_unix_s: 1,
        revision: "fixed".into(),
        edits: None,
        plan: Plan::new(&Args {
            smoke: true,
            ..Args::default()
        })?,
        machine: serde_json::json!({}),
        tools: BTreeMap::new(),
    };
    write_checked(dir, "manifest", &data)?;
    assert!(load_manifest(dir).is_ok());
    let absent = dir.join(data.plan.cases[0].id()).join("cell.json");
    let missing = load(dir).unwrap_err();
    assert!(missing.to_string().contains(&absent.display().to_string()));
    let mut partial = data;
    partial.plan.cases.pop();
    fs::write(
        dir.join("manifest.json"),
        serde_json::to_vec_pretty(&partial)?,
    )?;
    assert!(load_manifest(dir).is_err());
    Ok(())
}

#[test]
fn resume_checks_identity_and_allows_temperature_to_change() {
    let before = serde_json::json!({"driver":"a","device_sha256":"one","initial_temp_c":25,"power_limit_w":330.});
    let mut after = before.clone();
    after["initial_temp_c"] = 56.into();
    assert!(compatible(&before, &after));
    for key in [
        "driver",
        "device_sha256",
        "arch",
        "host",
        "nvcc",
        "power_limit_w",
    ] {
        let mut changed = after.clone();
        changed[key] = "other".into();
        assert!(!compatible(&before, &changed));
    }
}

#[test]
fn a_clean_run_rejects_code_changed_after_start() -> Result<()> {
    let tmp = tempfile::tempdir()?;
    let root = tmp.path();
    let repo = |args: &[&str]| -> Result<()> {
        let status = xtask::git_at(root)
            .args([
                "-c",
                "user.name=Fixture",
                "-c",
                "user.email=fixture@example.org",
                "-c",
                "commit.gpgsign=false",
                "-c",
                "core.hooksPath=/dev/null",
            ])
            .args(args)
            .status()?;
        ensure!(status.success(), "git fixture");
        Ok(())
    };
    repo(&["init", "-q"])?;
    fs::write(root.join("Cargo.toml"), "baseline")?;
    repo(&["add", "Cargo.toml"])?;
    repo(&["commit", "-qm", "baseline"])?;
    let manifest = Manifest {
        format: FORMAT,
        started_unix_s: 1,
        revision: source(root)?.0,
        edits: None,
        plan: fixture().0,
        machine: serde_json::json!({}),
        tools: BTreeMap::new(),
    };
    stable_source(root, &manifest)?;
    fs::write(root.join("Cargo.toml"), "modified")?;
    assert!(stable_source(root, &manifest).is_err());
    fs::write(root.join("Cargo.toml"), "baseline")?;
    stable_source(root, &manifest)?;
    fs::create_dir(root.join("crates"))?;
    fs::write(root.join("crates/extra.rs"), "new")?;
    assert!(stable_source(root, &manifest).is_err());
    fs::remove_file(root.join("crates/extra.rs"))?;
    repo(&["commit", "--allow-empty", "-qm", "another revision"])?;
    assert!(stable_source(root, &manifest).is_err());
    Ok(())
}

#[test]
fn portable_evidence_excludes_training_state_and_network_exports() {
    for file in [
        "initial/initial.json",
        "trained/policy.json",
        "verified/update.json",
        "actor.npz",
        "ema.f32",
    ] {
        assert!(!portable(Path::new(file)), "{file}");
    }
    for file in [
        "score-0/evaluation.json",
        "verified/training.json",
        "training/updates.tsv",
        "trained/result.json",
    ] {
        assert!(portable(Path::new(file)), "{file}");
    }
}
