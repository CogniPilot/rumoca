// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Optional paired training measurements for the pinned flat walking task.

use super::{Benchmark, MicroduckCudaArgs, checked, cuda_runtime, hash};
use crate::benchmark_cmd::cuda_radix::{median_ns, stage_policy_draws};
use anyhow::{Context, Result, ensure};
use std::{env, fs, path::Path, process::Command};

const WORLDS: usize = 24;
const STEPS: usize = 6;
const DECIMATION: usize = 4;
const JOINTS: usize = 15;

pub(super) fn validate(args: &MicroduckCudaArgs) -> Result<()> {
    if args.walking_reference.is_empty() {
        for trace in &args.walking_contact {
            ensure!(trace.is_dir(), "missing walking trace {}", trace.display());
        }
    } else {
        ensure!(
            args.walking_contact.len() == 1 && !args.walking_contact[0].try_exists()?,
            "paired walking comparison requires one fresh --walking-contact directory"
        );
    }
    if let Some(servo) = &args.walking_servo_cubin {
        ensure!(servo.is_file(), "missing servo {}", servo.display());
    }
    if let Some(build) = &args.walking_policy_build {
        for name in [
            "microduck_policy.cubin",
            "policy_actor.cubin",
            "update/policy_update.cubin",
        ] {
            ensure!(
                build.join(name).is_file(),
                "missing {name} in {}",
                build.display()
            );
        }
    }
    Ok(())
}

pub(super) fn prepare(
    benchmark: &Benchmark,
    args: &MicroduckCudaArgs,
    trace: &Path,
    build: &Path,
    servo: &Path,
) -> Result<()> {
    if let [python, checkpoint] = args.walking_reference.as_slice() {
        let samples = args
            .timing_samples
            .context("missing walking timing count")?;
        fs::create_dir(trace)?;
        stage_policy_draws(trace, JOINTS)?;
        let previous = env::var_os("PYTHONPATH").unwrap_or_default();
        let paths = std::iter::once(benchmark.training.with_file_name("agibot_speed"))
            .chain(env::split_paths(&previous));
        checked(cuda_runtime(
            Command::new(python)
                .env("PYTHONPATH", env::join_paths(paths)?)
                .arg(benchmark.training.join("capture_walking_contact.py"))
                .arg(checkpoint)
                .arg(trace)
                .arg("--worlds")
                .arg(WORLDS.to_string())
                .arg("--steps")
                .arg(STEPS.to_string())
                .args(["--seed", "17", "--policy-build"])
                .arg(build)
                .arg("--servo-cubin")
                .arg(servo)
                .arg("--ppo-epochs")
                .arg(args.ppo_epochs.unwrap_or(5).to_string())
                .arg("--timing-samples")
                .arg(samples.to_string())
                .args(
                    args.default_warp_control
                        .then_some("--default-warp-control"),
                ),
        )?)?;
        median_ns(&fs::read(trace.join("warp_ns.bin"))?, samples)?;
    }
    let epochs = epoch_count(trace)?;
    if let Some(expected) = args.ppo_epochs {
        ensure!(epochs == expected, "wrong epoch count in walking trace");
    }
    let update = build.join("update/policy_update.cubin");
    let staged = trace.join("policy_update.cubin");
    if staged.try_exists()? {
        ensure!(
            hash(&staged)? == hash(&update)?,
            "walking trace has a different PPO update cubin"
        );
    } else {
        fs::copy(update, staged)?;
    }
    Ok(())
}

fn epoch_count(trace: &Path) -> Result<u32> {
    let raw = fs::read(trace.join("ppo_epochs.bin"))?;
    let encoded = raw
        .try_into()
        .map_err(|_| anyhow::anyhow!("expected one epoch count"))?;
    let epochs = u32::try_from(i64::from_le_bytes(encoded))?;
    ensure!(epochs > 0, "PPO requires at least one epoch");
    Ok(epochs)
}

pub(super) fn report(trace: &Path, count: u32, args: &MicroduckCudaArgs) -> Result<()> {
    let native = median_ns(&fs::read(trace.join("native_ns.bin"))?, count)?;
    let epochs = epoch_count(trace)?;
    let rate = |ns: f64| (WORLDS * STEPS) as f64 * 1e9 / ns;
    println!(
        "MicroDuck hosted training, {WORLDS} worlds × {STEPS} decisions × {DECIMATION} physics ticks, {epochs} full-batch PPO epochs, {count} samples"
    );
    let show = |name: &str, ns: f64| {
        println!(
            "{name} median submit + sync {:.3} ms, {:.2} policy transitions/s, {:.2} world-steps/s",
            ns / 1e6,
            rate(ns),
            rate(ns) * DECIMATION as f64
        );
    };
    show("Rumoca", native);
    if !args.walking_reference.is_empty() {
        let warp = median_ns(&fs::read(trace.join("warp_ns.bin"))?, count)?;
        show("MuJoCo Warp deterministic ALL", warp);
        println!("Rumoca/Warp training throughput {:.4}×", warp / native);
    }
    if args.default_warp_control {
        let warp = median_ns(&fs::read(trace.join("warp_default_ns.bin"))?, count)?;
        show("Warp default reductions (throughput only)", warp);
        println!(
            "Rumoca/default Warp throughput {:.4}× (no parity assertion)",
            warp / native
        );
    }
    Ok(())
}
