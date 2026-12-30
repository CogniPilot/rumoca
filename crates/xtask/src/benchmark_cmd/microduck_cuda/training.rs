// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Optional paired training measurements for the pinned flat walking task.

use super::{Benchmark, MicroduckCudaArgs, checked, cuda_runtime, hash};
use crate::benchmark_cmd::cuda_radix::{self, median_ns, stage_policy_draws};
use crate::benchmark_cmd::gradient_widths::GradientWidths;
use crate::benchmark_cmd::training_drift::MICRODUCK_INPUTS;
use anyhow::{Context, Result, ensure};
use std::{collections::BTreeSet, env, ffi::OsString, fs, path::Path, process::Command};
use tempfile::TempDir;

const STEPS: usize = 6;
const DECIMATION: usize = 4;
const JOINTS: usize = 15;

/// Use each arm's own frozen inputs, including the restored state when running native first.
pub(super) fn seal_capture(
    args: &MicroduckCudaArgs,
    dir: &Path,
    warp: &Path,
    native: &Path,
) -> Result<()> {
    for (name, trace) in [("warp", warp), ("rumoca", native)] {
        let arm = dir.join(name);
        let mut inputs = String::new();
        for field in MICRODUCK_INPUTS {
            let digest = hash(&trace.join(format!("{field}.bin")))?;
            inputs.push_str(&format!("{digest}  {field}.bin\n"));
        }
        fs::write(arm.join("inputs.sha256"), inputs)?;
        fs::write(arm.join("worlds.bin"), args.walking_worlds.to_le_bytes())?;
        fs::write(arm.join("engine"), name)?;
    }
    Ok(())
}

fn trace_files(dir: &Path) -> Result<BTreeSet<OsString>> {
    let mut files = BTreeSet::new();
    for entry in fs::read_dir(dir)? {
        let entry = entry?;
        let name = entry.file_name();
        ensure!(entry.file_type()?.is_file(), "expected regular trace files");
        if !matches!(
            name.to_str(),
            Some("atomic_ns.bin" | "native_ns.bin" | "warp_ns.bin" | "warp_default_ns.bin")
        ) {
            files.insert(name);
        }
    }
    ensure!(
        files.contains(std::ffi::OsStr::new("warp_submissions.bin")),
        "native-first measurements need a trace with recorded graph counts"
    );
    Ok(files)
}

pub(super) fn stage_prior(source: &Path, output: &Path) -> Result<TempDir> {
    let parent = output.parent().context("missing trace parent")?;
    let snapshot = tempfile::Builder::new()
        .prefix("walking-replay-")
        .tempdir_in(parent)?;
    for file in trace_files(source)? {
        fs::copy(source.join(&file), snapshot.path().join(file))?;
    }
    Ok(snapshot)
}

pub(super) fn verify_prior(snapshot: &Path, trace: &Path, atomic: bool) -> Result<()> {
    let files = trace_files(snapshot)?;
    ensure!(
        files == trace_files(trace)?,
        "different deterministic trace fields"
    );
    for name in &files {
        ensure!(
            hash(&snapshot.join(name))? == hash(&trace.join(name))?,
            "fresh Warp capture differs from native input at {name:?}"
        );
    }
    fs::copy(snapshot.join("native_ns.bin"), trace.join("native_ns.bin"))?;
    if atomic {
        fs::copy(snapshot.join("atomic_ns.bin"), trace.join("atomic_ns.bin"))?;
    }
    println!(
        "microduck_order_v1\tfirst=rumoca\tverified_files={}",
        files.len()
    );
    Ok(())
}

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
    if args.build_walking_policy {
        let output = args
            .walking_policy_build
            .as_ref()
            .context("missing policy output")?;
        ensure!(
            matches!(args.cuda_arch.as_str(), "sm_86" | "sm_120"),
            "walking policy requires sm_86 or sm_120"
        );
        ensure!(
            !output.try_exists()?,
            "expected a fresh --walking-policy-build directory"
        );
    } else if let Some(build) = &args.walking_policy_build {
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

pub(super) fn new_policy(
    benchmark: &Benchmark,
    args: &MicroduckCudaArgs,
) -> Result<Option<cuda_radix::Args>> {
    if !args.build_walking_policy {
        return Ok(None);
    }
    let mut policy = cuda_radix::Args {
        compiler: benchmark.compiler.clone(),
        msl: benchmark.msl.clone(),
        output: args
            .walking_policy_build
            .clone()
            .context("missing policy output")?,
        cccl_include: args
            .cccl_include
            .clone()
            .context("missing --cccl-include")?,
        cudart_dir: args.cudart_dir.clone().context("missing --cudart-dir")?,
        nvcc: benchmark.nvcc.clone().into(),
        arch: benchmark.arch.clone(),
        full_source_roots: benchmark.full_source_roots,
        check: false,
    };
    policy.output = cuda_radix::create_build(&policy)?;
    Ok(Some(policy))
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
        stage_policy_draws(
            trace,
            JOINTS,
            args.walking_worlds as usize,
            args.walking_seed,
        )?;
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
                .arg("--seed")
                .arg(args.walking_seed.to_string())
                .arg("--policy-build")
                .arg(build)
                .arg("--servo-cubin")
                .arg(servo)
                .arg("--gradient-threads")
                .args(GradientWidths::arguments(&args.replay)?)
                .arg("--ppo-epochs")
                .arg(args.ppo_epochs.unwrap_or(5).to_string())
                .arg("--timing-samples")
                .arg(samples.to_string())
                .args(
                    args.walking_record_live
                        .as_ref()
                        .into_iter()
                        .flat_map(|dir| {
                            [
                                OsString::from("--record-live"),
                                dir.join("warp").into_os_string(),
                            ]
                        }),
                )
                .args(
                    args.walking_native_first
                        .as_ref()
                        .map(|dir| {
                            [
                                OsString::from("--grounded-state"),
                                dir.as_os_str().to_owned(),
                            ]
                        })
                        .into_iter()
                        .flatten(),
                )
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
    let atomic = if args.compare_nondeterministic {
        let atomic = median_ns(&fs::read(trace.join("atomic_ns.bin"))?, count)?;
        show("Rumoca nondeterministic reductions", atomic);
        println!(
            "Rumoca nondeterministic / deterministic throughput {:.4}×",
            native / atomic
        );
        Some(atomic)
    } else {
        None
    };
    if !args.walking_reference.is_empty() {
        let warp = median_ns(&fs::read(trace.join("warp_ns.bin"))?, count)?;
        show("MuJoCo Warp deterministic ALL", warp);
        println!(
            "Rumoca deterministic / Warp ALL training throughput {:.4}×",
            warp / native
        );
    }
    if args.default_warp_control {
        let warp = median_ns(&fs::read(trace.join("warp_default_ns.bin"))?, count)?;
        show(
            "MuJoCo Warp default nondeterministic NONE (throughput only)",
            warp,
        );
        println!(
            "Rumoca deterministic / default Warp throughput {:.4}× (no parity assertion)",
            warp / native
        );
        if let Some(atomic) = atomic {
            println!(
                "Rumoca nondeterministic / default Warp throughput {:.4}× (no parity assertion)",
                warp / atomic
            );
        }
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
    fn walking_policy_build_requires_toolkit_and_a_fresh_directory() -> Result<()> {
        let trace = tempfile::tempdir()?;
        let policy = trace.path().join("policy");
        let base = [
            "microduck",
            "compiler",
            "msl",
            "out",
            "--walking-contact",
            trace.path().to_str().unwrap(),
            "--walking-servo-build",
            "servo",
            "--walking-policy-build",
            policy.to_str().unwrap(),
        ];
        let parse = |flags: &[&str]| Cli::try_parse_from(base.iter().chain(flags));
        assert!(parse(&["--walking-seed", "101"]).is_err());
        let reuse = parse(&[])?.args;
        assert!(validate(&reuse).is_err());
        assert!(parse(&["--build-walking-policy"]).is_err());
        assert!(parse(&["--cccl-include", "include", "--cudart-dir", "lib"]).is_err());
        let flags = [
            "--build-walking-policy",
            "--cccl-include",
            "include",
            "--cudart-dir",
            "lib",
        ];
        let build = parse(&flags)?.args;
        validate(&build)?;
        let mut wrong_arch = build.clone();
        wrong_arch.cuda_arch = "sm_90".into();
        assert!(validate(&wrong_arch).is_err());
        fs::create_dir_all(policy.join("update"))?;
        assert!(validate(&build).is_err());
        for file in [
            "policy_actor.cubin",
            "microduck_policy.cubin",
            "update/policy_update.cubin",
        ] {
            fs::write(policy.join(file), [])?;
        }
        validate(&reuse)
    }

    #[test]
    fn native_first_never_reuses_timings_or_compares_different_traces() -> Result<()> {
        let previous = tempfile::tempdir()?;
        let fresh = tempfile::tempdir()?;
        for dir in [previous.path(), fresh.path()] {
            fs::write(dir.join("warp_submissions.bin"), 60_u32.to_le_bytes())?;
            fs::write(dir.join("policy_noise.bin"), [7, 8, 9])?;
        }
        fs::write(previous.path().join("native_ns.bin"), [11])?;
        fs::write(fresh.path().join("warp_ns.bin"), [12])?;
        let snapshot = stage_prior(previous.path(), fresh.path())?;
        assert!(!snapshot.path().join("native_ns.bin").exists());
        fs::write(snapshot.path().join("native_ns.bin"), [13])?;
        fs::write(fresh.path().join("policy_noise.bin"), [0, 0, 0])?;
        assert!(verify_prior(snapshot.path(), fresh.path(), false).is_err());
        assert!(!fresh.path().join("native_ns.bin").exists());
        fs::write(fresh.path().join("policy_noise.bin"), [7, 8, 9])?;
        verify_prior(snapshot.path(), fresh.path(), false)?;
        assert_eq!(fs::read(previous.path().join("native_ns.bin"))?, [11]);
        assert_eq!(fs::read(fresh.path().join("warp_ns.bin"))?, [12]);
        assert_eq!(fs::read(fresh.path().join("native_ns.bin"))?, [13]);
        Ok(())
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
        assert!(parse(&["--compare-nondeterministic"]).is_err());
        let mut both = policy.to_vec();
        both.push("--compare-nondeterministic");
        assert!(parse(&both).is_err());
        both.extend(["--timing-samples", "1"]);
        assert!(parse(&both).unwrap().args.compare_nondeterministic);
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
                "--walking-seed",
                "101",
            ]);
            parse(&flags)
        };
        for worlds in [1, 24, 320, 8192] {
            let options = paired(&worlds.to_string()).unwrap().args;
            assert_eq!(options.walking_worlds, worlds);
            assert_eq!(options.walking_seed, 101);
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
