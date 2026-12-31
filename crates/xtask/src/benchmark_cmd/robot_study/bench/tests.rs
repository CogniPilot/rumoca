// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{Method, Robot, archive, protocol};
use anyhow::Result;
use std::fs;

#[test]
fn fixed_widths_for_both_machines() -> Result<()> {
    for (smoke, n) in [(true, 18), (false, 54)] {
        let (_, p) = protocol(smoke)?;
        assert_eq!(p.cases.len(), n);
        for c in p
            .cases
            .iter()
            .filter(|c| c.method == Method::NablaPo && c.worlds != 1)
        {
            assert_eq!(
                c.worlds,
                match c.robot {
                    Robot::G1 => 2048,
                    Robot::Agibot => 2560,
                    Robot::Microduck => 512,
                }
            );
        }
    }
    Ok(())
}

#[test]
fn exchanges_evidence_only() -> Result<()> {
    let tmp = tempfile::tempdir()?;
    let run = tmp.path();
    let zip = run.join("results.zip");
    let out = run.join("import");
    fs::create_dir_all(run.join("evidence/sub"))?;
    fs::write(run.join("evidence/sub/sample"), "sample")?;
    fs::write(run.join("checkpoint"), "weights")?;
    archive::write(run, &zip)?;
    let written = zip::ZipArchive::new(fs::File::open(&zip)?)?;
    assert_eq!(
        written.file_names().collect::<Vec<_>>(),
        ["evidence/sub/sample"]
    );
    archive::extract(&zip, &out)?;
    assert_eq!(fs::read(out.join("evidence/sub/sample"))?, b"sample");
    assert!(!out.join("checkpoint").exists());
    Ok(())
}

#[test]
fn rejects_paths_outside_evidence() -> Result<()> {
    for path in [
        "other",
        "evidence/../escape",
        "evidence/../../escape",
        "/evidence/test",
        "evidence\\test",
    ] {
        let tmp = tempfile::tempdir()?;
        let file = tmp.path().join("test.zip");
        let mut zip = zip::ZipWriter::new(fs::File::create_new(&file)?);
        zip.start_file(path, zip::write::SimpleFileOptions::default())?;
        zip.finish()?;
        assert!(archive::extract(&file, &tmp.path().join("import")).is_err());
        assert!(!tmp.path().join("escape").exists());
    }
    Ok(())
}

use super::{
    capture, compare, finish,
    study::{
        Case, Engine, Sample,
        curve::{Curve, Point},
    },
};
use serde_json::json;
use std::path::Path;

// Fixture values exercise the entire handoff, without GPU access or downloads.
fn samples(case: &Case) -> Result<Vec<Sample>> {
    let mut rows = Vec::new();
    let mut curve = Curve::default();
    let mut quality = Default::default();
    let mut blocks = vec!["full"];
    if case.method == Method::Ppo {
        blocks = vec![
            "rumoca-first",
            if case.engines.contains(&Engine::Nabla) {
                "nabla-first"
            } else {
                "warp-first"
            },
        ];
    } else if case.robot != Robot::Microduck {
        curve.0.insert(
            3,
            Point {
                wall_s: 1.,
                success: 0.5,
                no_fall: 1.,
                tracking_return: 0.8,
                object_err: 0.05,
                ori_max_deg: 10.,
            },
        );
        quality = curve.summary()?;
    }
    for &engine in &case.engines {
        for &block in &blocks {
            rows.push(Sample {
                engine,
                seed: 0,
                block: block.into(),
                transitions: case.decisions(true) * case.worlds as u64,
                seconds: 1.,
                evidence: "sample".into(),
                quality: quality.clone(),
                curve: curve.clone(),
            });
        }
    }
    Ok(rows)
}

fn fixture(dir: &Path, name: &str, revision: &str) -> Result<()> {
    let (_, plan) = protocol(true)?;
    let dir = dir.join("evidence");
    fs::create_dir_all(&dir)?;
    let digest = "a".repeat(64);
    capture::write_checked(
        &dir,
        "manifest",
        &json!({"format":capture::FORMAT,"started_unix_s":1,
        "revision":revision,"machine":{"name":name},"tools":{"compiler":digest},"plan":plan}),
    )?;
    let mut cases = serde_json::Map::new();
    for case in &plan.cases {
        let cell = dir.join(case.id());
        fs::create_dir(&cell)?;
        let path = cell.join("sample");
        fs::write(&path, "test")?;
        capture::write_checked(
            &cell,
            "cell",
            &json!({"case":case,"samples":samples(case)?,
            "files":{"sample":super::hash(&path)?}}),
        )?;
        if case.engines.contains(&Engine::Rumoca) {
            let stages = super::compile::test_models(case)?
                .iter()
                .map(|m| json!({"model":m,"stage":"test","sha256":{"out.cu":digest}}))
                .collect::<Vec<_>>();
            cases.insert(case.id(),json!({"stages":stages,"passes":[{"wall_seconds":1.,"stage_seconds":vec![0.5;stages.len()]}],
                "median_seconds":1.,"max_seconds":1.}));
        }
    }
    capture::write_checked(
        &dir,
        "compile",
        &json!({"metric":super::compile::METRIC,"compiler_sha256":digest,
        "build_jobs":10,"cases":cases}),
    )
}

#[test]
fn returns_two_devices_and_rejects_a_different_revision_or_corrupt_timing() -> Result<()> {
    let tmp = tempfile::tempdir()?;
    let root = tmp.path();
    let a = root.join("a");
    let b = root.join("b");
    fixture(&a, "GPU A", "rev1")?;
    fixture(&b, "GPU B", "rev1")?;
    let archives = [finish(&a)?, finish(&b)?];
    compare(&archives, &root.join("joined"))?;
    for file in ["compilation.tsv", "results.tsv"] {
        let table = fs::read_to_string(root.join("joined").join(file))?;
        assert_eq!(table.lines().count(), 25);
        assert!(table.contains("GPU A") && table.contains("GPU B"));
    }
    let c = root.join("c");
    fixture(&c, "GPU C", "rev2")?;
    assert!(compare(&[a.clone(), c], &root.join("changed")).is_err());
    fs::write(a.join("evidence/compile.json"), "{}")?;
    assert!(compare(&[a], &root.join("damaged")).is_err());
    Ok(())
}
