// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Reproduce the archived four-row prescribed-contact experiment. The external
//! host requires RUMOCA_FUSED_CONTACT=1, MICRODUCK_PROBE_CONTACT=1,
//! RUMOCA_POSE_STAGE=1 and RUMOCA_SEQUENCE_SIZE=24 in the launching shell.
//! Set RUMOCA_REPLAY_TRACE=1 for the trace invocation only, then unset it.
//! The original runner checks statuses for all lanes and traces the first,
//! middle and last lanes. Warp reports trajectory errors for the first lane.

use super::{checked, cuda_runtime, hash, log};
use crate::benchmark_cmd::microduck_speed::median;
use anyhow::{Context, Result, ensure};
use serde::Deserialize;
use std::{
    fs::{self, File},
    path::Path,
    process::Command,
};

const HOST: &str = "contact-device-sequence/run";
const CUBIN: &str = "contact-batched-five-rhs/device/ensemble-r128.cubin";
const TRACE: &str = "contact-batched-five-rhs/warp-paired/trace-width-24.csv";
const WORLDS: [usize; 2] = [1024, 8192];

fn verify_archive(root: &Path) -> Result<()> {
    for (file, digest) in [
        (
            HOST,
            "5ae8590927161af4ead46590cced2ac34f5c3cb677df090c204f642ec79a7d14",
        ),
        (
            CUBIN,
            "06f079f2d6d8bc12deb55beea06d855d4d0a296a772f964b68de82e7730f0e8f",
        ),
        (
            TRACE,
            "cf8c8e803d93bb96e654adb1004b8021085ee15ef1ac8cdb22a5247dfa4f52bc",
        ),
        (
            "warp-reference.py",
            "be6e8c90cc7339dcec2fb3335190ee412aa7d463c8604e2461b0080b6fe2338d",
        ),
        (
            "cpu/contact-native-newton.csv",
            "f822d29e34cea061a35165bffddd223134b2cf17925f9b725a9297e1dd5f41f0",
        ),
        (
            "../microduck-mujoco/contact.xml",
            "f80ff64f9ac2367eb9a3ed82195939ca64f625913fe735d88e1902da8c1f5207",
        ),
        (
            "../microduck-mujoco/contact-1.input.jsonl",
            "c085520f2672d8c4a8e42ec3800163b3b7baa789e17c36a628a18bea9c7686d2",
        ),
        (
            "../microduck-mujoco/rig.json",
            "cc2662fca7405d23e7166a83ad2b17939d5cea75d9cb620f331536fcc098a6d1",
        ),
    ] {
        ensure!(
            hash(&root.join(file))? == digest,
            "unexpected archived {file}"
        );
    }
    Ok(())
}

fn check_host(dir: &Path, name: &str, worlds: usize) -> Result<()> {
    let diagnostic = fs::read_to_string(dir.join(format!("{name}.log")))?;
    let score = format!(
        "parallel inertia, factors, and solver consumption score {} for {worlds} worlds",
        446 * worlds
    );
    ensure!(
        diagnostic
            .lines()
            .any(|s| s == "set prescribed contact status 0")
            && diagnostic.lines().any(|s| s == score),
        "missing prescribed contact or incomplete solver consumption in {name}.log at {worlds} worlds"
    );
    Ok(())
}

fn host(root: &Path, dir: &Path, name: &str, worlds: usize) -> Result<()> {
    // The external host takes a model identifier, batch, per-lane arena and block width.
    let mut run = Command::new(root.join(HOST));
    run.arg(root.join(CUBIN))
        .arg("dc3e14c6-ffa1-4304-9c6b-279e3f2b48f3")
        .arg(worlds.to_string())
        .args(["19968", "32"])
        .stdout(File::create_new(dir.join(name))?)
        .stderr(File::create_new(dir.join(format!("{name}.log")))?);
    checked(cuda_runtime(&mut run)?).with_context(|| format!("see {name}.log"))?;
    check_host(dir, name, worlds)
}

#[derive(Deserialize)]
struct Candidate {
    lanes: usize,
    width: usize,
    #[serde(rename = "stepSeconds")]
    seconds: f64,
}

fn candidate(root: &Path, dir: &Path, worlds: usize, trial: usize, last: &str) -> Result<f64> {
    let name = format!("candidate-{trial}.json");
    host(root, dir, &name, worlds)?;
    let text = fs::read_to_string(dir.join(name))?;
    let run: Candidate = serde_json::from_str(&text)?;
    // Both the archived CSV and the timed host print all 64 components with %.17g.
    ensure!(
        run.lanes == worlds && run.width == 32 && text.contains(&format!("\"state\":[{last}]")),
        "archived contact final state or dimensions changed at {worlds} worlds, pair {trial}"
    );
    ensure!(
        run.seconds.is_finite() && run.seconds > 0.,
        "invalid contact timing"
    );
    Ok(run.seconds * 1e6)
}

#[derive(Deserialize)]
struct Accuracy {
    scene: String,
    batch: usize,
    precision: String,
    contacts: usize,
    constraints_first_world: usize,
    max_errors: [f64; 3],
}

#[derive(Deserialize)]
struct Reference {
    scene: String,
    batch: usize,
    #[serde(rename = "stepSeconds")]
    seconds: f64,
    runs: Vec<f64>,
}

fn reference(root: &Path, python: &Path, dir: &Path, worlds: usize, trial: usize) -> Result<f64> {
    let path = dir.join(format!("warp-{trial}.log"));
    let mut run = Command::new(python);
    run.arg("-B")
        .arg(root.join("warp-reference.py"))
        .args(["newton", "contact"])
        .arg(worlds.to_string())
        .env("OPENBLAS_NUM_THREADS", "1")
        .env("OMP_NUM_THREADS", "1")
        .env("MKL_NUM_THREADS", "1");
    log(cuda_runtime(&mut run)?, &path)?;
    let text = fs::read_to_string(path)?;
    let mut rows = text.lines().filter(|s| s.starts_with('{'));
    let check: Accuracy = serde_json::from_str(rows.next().context("missing Warp trajectory")?)?;
    let timing: Reference = serde_json::from_str(rows.next().context("missing Warp timings")?)?;
    ensure!(
        rows.next().is_none()
            && check.scene == "contact"
            && timing.scene == "contact"
            && check.batch == worlds
            && timing.batch == worlds
            && check.contacts == worlds
            && check.constraints_first_world == 4
            && check.precision.contains("float32"),
        "unexpected Warp contact workload for {worlds} worlds, pair {trial}"
    );
    // Upper bounds from all seven archived warp-paired/mujoco-*.json runs.
    let bounds = [
        1.0475557987721373e-7,
        1.3029573135980854e-6,
        6.268556562716299e-5,
    ];
    ensure!(
        check
            .max_errors
            .into_iter()
            .zip(bounds)
            .all(|(e, b)| (0.0..=b).contains(&e)),
        "Warp q/v/a errors exceed the archived values: {:?}",
        check.max_errors
    );
    ensure!(
        timing.runs.len() == 10 && (median(timing.runs)? - timing.seconds).abs() <= 1e-15,
        "unexpected Warp sample count or median"
    );
    Ok(timing.seconds * 1e6)
}

pub(super) fn compare(archive: &Path, python: &Path, out: &Path, trace: bool) -> Result<()> {
    let root = archive.canonicalize()?;
    verify_archive(&root)?;
    let expected = fs::read_to_string(root.join(TRACE))?;
    let last = expected
        .lines()
        .last()
        .and_then(|s| s.strip_prefix("24,0,"))
        .context("missing final archived contact state")?;
    for worlds in WORLDS {
        let dir = out.join(format!("contact-{worlds}"));
        if trace {
            fs::create_dir(&dir)?;
            host(&root, &dir, "trace.csv", worlds)?;
        }
        check_host(&dir, "trace.csv", worlds)?;
        ensure!(
            fs::read_to_string(dir.join("trace.csv"))? == expected,
            "contact trace differs from archived 24-tick replay at {worlds} worlds"
        );
        println!("Verified archived contact trace at {worlds} worlds (25 samples)");
    }
    if trace {
        return Ok(());
    }
    for worlds in WORLDS {
        let dir = out.join(format!("contact-{worlds}"));
        let mut native = Vec::new();
        let mut warp = Vec::new();
        let mut ratios = Vec::new();
        for trial in 1..=5 {
            let a = || candidate(&root, &dir, worlds, trial, last);
            let b = || reference(&root, python, &dir, worlds, trial);
            if trial % 2 == 1 {
                native.push(a()?);
                warp.push(b()?);
            } else {
                warp.push(b()?);
                native.push(a()?);
            }
            ratios.push(warp[trial - 1] / native[trial - 1]);
        }
        println!(
            "Archived prescribed contact, {worlds} worlds: {:.3} us/batch step, Warp {:.3} us, median paired {:.4}x",
            median(native)?,
            median(warp)?,
            median(ratios)?
        );
    }
    Ok(())
}
