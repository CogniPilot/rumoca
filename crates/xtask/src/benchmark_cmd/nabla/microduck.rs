// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! The upstream sphere-foot MicroDuck with XL330 servos, without a policy.

use super::{ENGINE, checked};
use crate::benchmark_cmd::microduck_cuda::hash;
use anyhow::{Context, Result, ensure};
use serde_json::Value;
use std::{fs, path::Path, process::Command};

const BAM: &str = "bam:xl330/m6:kp_fw=200:vin_nom=7.4:vin_min=6:max_current=firmware";
const XML: &str = "b4dcf7a3d889e9ba8d02d3e4be5b479621313ba6cdd8d5f6219c047779b66f39";
const METADATA: &str = "0660b058aa1260f9545d70d4ac2160cecd82339ef7596fe41a7f9ad78aae876e";

pub(super) fn invoke(
    checkout: &Path,
    output: &Path,
    worlds: u32,
    reference: impl Fn() -> Command,
) -> Result<()> {
    let fixture = checkout.join("fixtures/robots/microduck/microduck_spheres4");
    ensure!(
        hash(&fixture.with_extension("xml"))? == XML
            && hash(&fixture.with_extension("json"))? == METADATA,
        "unexpected MicroDuck sphere-foot fixture"
    );
    let python = || {
        let mut cmd = reference();
        cmd.env("DK_ENGINE", "tree")
            .env("XLA_PYTHON_CLIENT_PREALLOCATE", "false")
            .env_remove("PAPER_BENCH_QUICK");
        cmd
    };
    fs::create_dir_all(output)?;
    checked(
        python()
            .args([
                "scripts/bam_check.py",
                "--model",
                "microduck",
                "--backend",
                "jax",
                "--out",
            ])
            .arg(output.join("gate.json"))
            .arg("--dump")
            .arg(output.join("gate.npz")),
    )?;
    check_gate(&read(output, "gate.json")?)?;
    checked(
        python()
            .arg(
                crate::repo_root()
                    .join("examples/benchmarks/microduck_training/nabla_reference.py"),
            )
            .arg("--worlds")
            .arg(worlds.to_string())
            .arg("--output")
            .arg(output),
    )
}

fn read(output: &Path, name: &str) -> Result<Value> {
    Ok(serde_json::from_slice(&fs::read(output.join(name))?)?)
}

fn check_setup(data: &Value) -> Result<()> {
    let provenance = &data["provenance"];
    ensure!(
        provenance["nablaengine"]["commit"] == ENGINE[..7]
            && provenance["nablaengine"]["dirty"] == false
            && provenance["packages"]["mujoco"] == "3.17.0"
            && provenance["environment"]["DK_ENGINE"] == "tree"
            && data["engine"] == "g1" // Upstream name for the single-tree engine.
            && data["bam"] == BAM
            && data["iterations"] == 10
            && data["substeps"] == 4,
        "unexpected MicroDuck revision, engine, servo or solver settings"
    );
    Ok(())
}

fn check_gate(data: &Value) -> Result<()> {
    check_setup(data)?;
    ensure!(
        data["check"] == "bam_check"
            && data["model"] == "microduck"
            && data["backend"] == "jax"
            && data["seed"] == 0
            && data["ok"] == true
            && data["gates"].as_object().is_some_and(|gates| {
                gates.len() == 5 && gates.values().all(|g| g["ok"] == true)
            })
            && data["one_step"]["worlds"] == 64
            && data["one_step"]["unsupported_worlds"] == 0
            && data["one_step"]["supply_passed_through"] == true
            && data["rollout"]["rollouts"] == 16
            && data["rollout"]["steps"] == 25,
        "missing or failed upstream MicroDuck BAM check"
    );
    Ok(())
}

fn positive(value: &Value) -> Result<f64> {
    value
        .as_f64()
        .filter(|v| v.is_finite() && *v > 0.)
        .context("invalid MicroDuck timing")
}

fn timing(cell: &Value, worlds: u32) -> Result<(f64, f64)> {
    let measure = &cell["timing"];
    let calls = measure["n"].as_u64().context("missing calls per round")?;
    ensure!(
        cell["worlds"] == worlds
            && cell["with_contact"]
                .as_u64()
                .is_some_and(|n| (1..=u64::from(worlds)).contains(&n))
            && cell["first_contact"]
                .as_u64()
                .is_some_and(|i| i < u64::from(worlds))
            && calls > 0
            && measure["kept_rounds"] == 5
            && measure["warmup_calls"].as_u64().is_some_and(|n| n >= 5)
            && measure["warmup_s"].as_f64().is_some_and(|s| s >= 1.),
        "incorrect MicroDuck batch, contacts or timing protocol"
    );
    let ms = positive(&measure["ms"]["median"])?;
    let latency = if calls == 1 {
        ms
    } else {
        positive(&measure["latency_ms_median"])?
    };
    Ok((ms, latency))
}

pub(super) fn report(output: &Path, worlds: u32) -> Result<()> {
    check_gate(&read(output, "gate.json")?)?;
    let data = read(output, "timing.json")?;
    check_setup(&data)?;
    let gpu = data["gpu"].as_str().context("missing GPU")?;
    println!("NablaEngine MicroDuck, sphere feet + BAM, {gpu}, 4 × 5 ms physics per control step");
    for (key, n) in [("single", 1), ("batch", worlds)] {
        let cell = &data[key];
        let (ms, latency) = timing(cell, n)?;
        let rate = f64::from(n) * 1000. / ms;
        println!(
            "{n} worlds ({} with final contact), median {ms:.5} ms, synchronized latency {latency:.5} ms, {rate:.1} control steps/s, {:.1} physics ticks/s",
            cell["with_contact"],
            rate * 4.
        );
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn requires_the_pinned_microduck_servo_and_successful_upstream_check() {
        let mut gate = json!({
            "provenance": {
                "nablaengine":{"commit":&ENGINE[..7],"dirty":false},
                "packages":{"mujoco":"3.17.0"}, "environment":{"DK_ENGINE":"tree"}
            },
            "engine":"g1", "bam":BAM, "iterations":10, "substeps":4,
            "check":"bam_check", "model":"microduck", "backend":"jax", "seed":0, "ok":true,
            "gates":{"v":{"ok":true},"max":{"ok":true},"tau":{"ok":true},"ext":{"ok":true},"rollout":{"ok":true}},
            "one_step":{"worlds":64,"unsupported_worlds":0,"supply_passed_through":true},
            "rollout":{"rollouts":16,"steps":25}
        });
        check_gate(&gate).unwrap();
        gate["bam"] = json!("none");
        assert!(check_gate(&gate).is_err());
        gate["bam"] = json!(BAM);
        gate["gates"]["tau"]["ok"] = json!(false);
        assert!(check_gate(&gate).is_err());
    }

    #[test]
    fn distinguishes_queued_throughput_from_synchronized_latency() {
        let mut cell = json!({
            "worlds":8192,"with_contact":5132,"first_contact":1,
            "timing":{"n":200,"warmup_s":1.0,"warmup_calls":256,"kept_rounds":5,
                      "ms":{"median":1.2},"latency_ms_median":1.3}
        });
        assert_eq!(timing(&cell, 8192).unwrap(), (1.2, 1.3));
        assert!(timing(&cell, 1).is_err());
        cell["timing"]["n"] = json!(1);
        assert_eq!(timing(&cell, 8192).unwrap(), (1.2, 1.2));
        cell["with_contact"] = json!(0);
        assert!(timing(&cell, 8192).is_err());
    }
}
