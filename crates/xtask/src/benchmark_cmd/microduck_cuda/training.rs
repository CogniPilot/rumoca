// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Optional paired training measurements for the pinned flat walking task.

use super::{Benchmark, MicroduckCudaArgs, checked, cuda_runtime, hash};
use crate::benchmark_cmd::cuda_radix::{median_ns, stage_policy_draws};
use anyhow::{Context, Result, ensure};
use std::{env, fs, path::Path, process::Command};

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
        stage_policy_draws(trace, JOINTS, args.walking_worlds as usize)?;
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
                .arg(args.walking_worlds.to_string())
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
                    args.reuse_physics_graphs
                        .then_some("--reuse-physics-graphs"),
                )
                .args(
                    args.default_warp_control
                        .then_some("--default-warp-control"),
                ),
        )?)?;
        median_ns(&fs::read(trace.join("warp_ns.bin"))?, samples)?;
    }
    world_count(trace, args.walking_worlds)?;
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

fn world_count(trace: &Path, requested: u32) -> Result<usize> {
    // Each hosted rollout records a reset flag on every physics tick and
    // a reward at every decision. These fields also exist in legacy captures.
    let reset = fs::read(trace.join("reset.bin"))?;
    let (flags, tail) = reset.as_chunks::<4>();
    let worlds = flags
        .iter()
        .take_while(|&&flag| i32::from_le_bytes(flag) == 1)
        .count();
    ensure!(
        worlds == requested as usize,
        "walking trace has {worlds} worlds, expected {requested}"
    );
    ensure!(
        tail.is_empty()
            && flags.len() == STEPS * DECIMATION * worlds
            && flags[worlds..].iter().all(|&flag| flag == [0; 4]),
        "expected {STEPS} walking decisions without intermediate resets"
    );
    ensure!(
        fs::metadata(trace.join("policy_reward.bin"))?.len()
            == (STEPS * worlds * size_of::<f64>()) as u64,
        "walking reward count does not match {worlds} worlds"
    );
    Ok(worlds)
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
    let worlds = world_count(trace, args.walking_worlds)?;
    let native = median_ns(&fs::read(trace.join("native_ns.bin"))?, count)?;
    let epochs = epoch_count(trace)?;
    let rate = |ns: f64| (worlds * STEPS) as f64 * 1e9 / ns;
    println!(
        "MicroDuck hosted training, {worlds} worlds × {STEPS} decisions × {DECIMATION} physics ticks, {epochs} full-batch PPO epochs, {count} samples"
    );
    let show = |name: &str, ns: f64| {
        println!(
            "{name} median submit + sync {:.3} ms, {:.2} policy transitions/s, {:.2} world-steps/s",
            ns / 1e6,
            rate(ns),
            rate(ns) * DECIMATION as f64
        );
    };
    show("Rumoca deterministic reductions", native);
    if !args.walking_reference.is_empty() {
        let warp = median_ns(&fs::read(trace.join("warp_ns.bin"))?, count)?;
        show("MuJoCo Warp deterministic ALL", warp);
        println!("Rumoca/Warp training throughput {:.4}×", warp / native);
    }
    if args.default_warp_control {
        let warp = median_ns(&fs::read(trace.join("warp_default_ns.bin"))?, count)?;
        show(
            "MuJoCo Warp default nondeterministic NONE (throughput only)",
            warp,
        );
        println!(
            "Rumoca/default Warp throughput {:.4}× (no parity assertion)",
            warp / native
        );
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use clap::{Parser, error::ErrorKind};

    #[derive(Debug, Parser)]
    struct Cli {
        #[command(flatten)]
        args: MicroduckCudaArgs,
    }

    #[test]
    fn walking_worlds_is_bounded_and_specific_to_hosted_rollouts() {
        let base = [
            "microduck",
            "compiler",
            "msl",
            "out",
            "--walking-contact",
            "trace",
        ];
        let policy = [
            "--walking-servo-cubin",
            "servo",
            "--walking-policy-build",
            "policy",
        ];
        let parse = |flags: &[&str]| Cli::try_parse_from(base.iter().chain(flags));
        assert_eq!(parse(&[]).unwrap().args.walking_worlds, 24);
        assert_eq!(parse(&policy).unwrap().args.walking_worlds, 24);
        assert_eq!(
            parse(&["--walking-worlds", "320"]).unwrap_err().kind(),
            ErrorKind::MissingRequiredArgument
        );
        let paired = |worlds: &str| {
            let mut flags = policy.to_vec();
            flags.extend([
                "--walking-worlds",
                worlds,
                "--walking-reference",
                "python",
                "checkpoint",
                "--timing-samples",
                "3",
            ]);
            parse(&flags)
        };
        for worlds in [1, 24, 320, 8192] {
            let options = paired(&worlds.to_string()).unwrap().args;
            assert_eq!(options.walking_worlds, worlds);
            assert_eq!(options.timing_samples, Some(3));
        }
        assert!(paired("0").is_err());
        assert!(paired("8193").is_err());
    }

    #[test]
    fn walking_trace_count_matches_physics_and_policy_samples() -> Result<()> {
        let trace = tempfile::tempdir()?;
        let dir = trace.path();
        for worlds in [1_usize, 24, 320] {
            let mut flags = vec![[0; 4]; STEPS * DECIMATION * worlds];
            flags[..worlds].fill(1_i32.to_le_bytes());
            fs::write(dir.join("reset.bin"), flags.as_flattened())?;
            let rewards = vec![0; STEPS * worlds * size_of::<f64>()];
            fs::write(dir.join("policy_reward.bin"), &rewards)?;
            assert_eq!(world_count(dir, worlds as u32)?, worlds);
            assert!(world_count(dir, worlds as u32 + 1).is_err());
            fs::write(dir.join("policy_reward.bin"), &rewards[1..])?;
            assert!(world_count(dir, worlds as u32).is_err());
        }
        Ok(())
    }
}
