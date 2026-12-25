// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Optional independent per-world controls and outputs for the chained replay.

use super::super::{median_ns, stage_policy_draws};
use super::{DOFS, Format, NewtonInitArgs, SAMPLES, checked, collision_trace, write_field};
use anyhow::{Context, Result, ensure};
use std::{
    fs::{self, File},
    path::{Path, PathBuf},
    process::Command,
};
use zip::ZipArchive;

const ACTIONS: usize = 29;
const FEATURES: usize = 32;
const DECISIONS: usize = SAMPLES / 4;

/// Keep the oracle's runtime, CUDA modules and device allocations out of the native process.
pub(super) fn reference(
    root: &Path,
    output: &Path,
    args: &NewtonInitArgs,
) -> Result<Option<PathBuf>> {
    let [python, xml] = args.compare_warp.as_slice() else {
        return Ok(None);
    };
    let samples = args.rollout_samples.context("expected --rollout-samples")?;
    let trace = output.join("reference.npz");
    let mut command = Command::new(python);
    command
        .arg(root.join("examples/benchmarks/agibot_speed/warp_newton.py"))
        .arg(xml)
        .arg("collision")
        .arg(&trace)
        .arg("--worlds")
        .arg(SAMPLES.to_string())
        .args([
            "--rollout-batch",
            "--deterministic",
            "--post-line-gradient",
            "--euler",
            "--motor-seed",
            "157",
            "--contact-rows",
            "--collision",
            "--timing-samples",
        ])
        .arg(samples.to_string());
    if args.compare_implicitfast {
        command.arg("--implicitfast");
    }
    if args.compare_warp_default {
        command.arg("--time-default");
    }
    if let Some(build) = &args.policy_build {
        stage_policy_draws(output, ACTIONS)?;
        command.arg("--policy-build").arg(build);
        if let Some(epochs) = args.ppo_epochs {
            command.arg("--ppo-epochs").arg(epochs.to_string());
        }
    }
    checked(&mut command)?;
    Ok(Some(trace))
}

pub(super) fn stage(
    zip: &mut ZipArchive<File>,
    target: &Path,
    args: &NewtonInitArgs,
) -> Result<()> {
    if !zip.file_names().any(|name| name == "batch_ctrl.npy") {
        ensure!(
            args.policy_build.is_none(),
            "policy comparison needs independent controls"
        );
        ensure!(
            args.rollout_samples.is_none(),
            "timing requires --rollout-batch capture"
        );
        return Ok(());
    }
    if let Some(build) = &args.policy_build {
        stage_policy(zip, target, build)?;
        if let Some(epochs) = args.ppo_epochs {
            stage_update(zip, target, build, epochs)?;
        }
    }
    if let Some(samples) = args.rollout_samples {
        fs::write(target.join("rollout_samples.bin"), samples.to_le_bytes())?;
        if !args.compare_warp.is_empty() {
            write_field(zip, target, "warp_ns", Format::U64, &[samples as usize])?;
            if args.compare_warp_default {
                write_field(
                    zip,
                    target,
                    "warp_default_ns",
                    Format::U64,
                    &[samples as usize],
                )?;
            }
        }
    }
    use Format::{F32, I32};
    if collision_trace::has_attachments(zip)? {
        for (name, width) in collision_trace::ATTACHMENT_OUTPUTS {
            write_field(
                zip,
                target,
                &format!("batch_{name}"),
                F32,
                &[SAMPLES, SAMPLES, width],
            )?;
        }
    }
    for (name, storage, width) in [
        ("ctrl", F32, 31),
        ("contact_count", I32, 1),
        ("ne", I32, 1),
        ("nf", I32, 1),
        ("nl", I32, 1),
        ("nefc", I32, 1),
        ("solver_niter", I32, 1),
        ("qacc", F32, DOFS),
        ("qfrc_constraint", F32, DOFS),
        ("euler_step_acceleration", F32, DOFS),
        ("euler_output_qpos", F32, 68),
        ("euler_output_qvel", F32, DOFS),
        ("euler_output_time", F32, 1),
        ("euler_output_overflow", I32, 1),
        ("euler_output_qacc_warmstart", F32, DOFS),
    ] {
        let shape = [SAMPLES, SAMPLES, width];
        let rank = if width == 1 { 2 } else { 3 };
        write_field(
            zip,
            target,
            &format!("batch_{name}"),
            storage,
            &shape[..rank],
        )?;
    }
    Ok(())
}

fn stage_update(
    zip: &mut ZipArchive<File>,
    target: &Path,
    build: &Path,
    epochs: u32,
) -> Result<()> {
    fs::copy(
        build.join("update/policy_update.cubin"),
        target.join("policy_update.cubin"),
    )?;
    write_field(zip, target, "ppo_epochs", Format::I64, &[])?;
    ensure!(
        fs::read(target.join("ppo_epochs.bin"))? == i64::from(epochs).to_le_bytes(),
        "wrong PPO epoch count in reference"
    );
    for name in ["ppo_weights", "ppo_first", "ppo_second"] {
        write_field(zip, target, name, Format::F64, &[ACTIONS + 1, FEATURES])?;
    }
    Ok(())
}

fn stage_policy(zip: &mut ZipArchive<File>, target: &Path, build: &Path) -> Result<()> {
    let signals = build.join("signals");
    for (directory, name) in [
        (build, "policy_actor.cubin"),
        (signals.as_path(), "policy_signals.cubin"),
        (signals.as_path(), "policy_signals_bridge.cubin"),
    ] {
        fs::copy(directory.join(name), target.join(name))?;
    }
    let layout: toml::Table =
        fs::read_to_string(signals.join("generated/policy_signals_layout.toml"))?.parse()?;
    let mut fields = Vec::new();
    for field in [
        "y_stride",
        "p_stride",
        "workspace",
        "observation",
        "action",
        "motorEffort",
        "trainingReward",
        "terminal",
        "command",
        "standingPosition",
    ] {
        let value = layout
            .get(field)
            .and_then(toml::Value::as_integer)
            .with_context(|| format!("missing policy port {field}"))?;
        fields.push(u32::try_from(value)?.to_le_bytes());
    }
    fs::write(target.join("policy_layout.bin"), fields.as_flattened())?;
    for (name, shape) in [
        ("policy_weights", &[ACTIONS, FEATURES][..]),
        ("policy_noise", &[DECISIONS, SAMPLES, ACTIONS]),
        ("policy_observation", &[DECISIONS, SAMPLES, FEATURES]),
        ("policy_action", &[DECISIONS, SAMPLES, ACTIONS]),
        ("policy_reward", &[DECISIONS, SAMPLES]),
        ("policy_terminal", &[DECISIONS, SAMPLES]),
    ] {
        write_field(zip, target, name, Format::F64, shape)?;
    }
    Ok(())
}

pub(super) fn report(target: &Path, samples: u32, args: &NewtonInitArgs) -> Result<()> {
    let native = median_ns(&fs::read(target.join("native_ns.bin"))?, samples)?;
    let rate = |ns: f64| (SAMPLES * SAMPLES) as f64 * 1e9 / ns;
    let workload = match (args.ppo_epochs, args.policy_build.is_some()) {
        (Some(epochs), _) => format!("Hosted linear training, {epochs} full-batch PPO epochs"),
        (None, true) => String::from("Closed-loop rollout (no PPO)"),
        (None, false) => String::from("Physics only (no PPO)"),
    };
    println!(
        "{workload}, {SAMPLES} worlds × {SAMPLES} substeps, {samples} samples, median submit + sync: Rumoca {:.3} ms, {:.2} world-steps/s",
        native / 1e6,
        rate(native)
    );
    if !args.compare_warp.is_empty() {
        let reference = median_ns(&fs::read(target.join("warp_ns.bin"))?, samples)?;
        println!(
            "MuJoCo Warp 4.1.0 deterministic ALL {:.3} ms, {:.2} world-steps/s, Rumoca/Warp throughput {:.4}×",
            reference / 1e6,
            rate(reference),
            reference / native
        );
        if args.policy_build.is_some() {
            println!(
                "{workload} policy transitions/s: Rumoca {:.2}, Warp {:.2}",
                rate(native) / 4.0,
                rate(reference) / 4.0
            );
        }
        if args.compare_warp_default {
            let default = median_ns(&fs::read(target.join("warp_default_ns.bin"))?, samples)?;
            println!(
                "Warp default (unordered reductions, throughput only): {:.3} ms, {:.2} policy transitions/s, Rumoca/Warp default {:.4}×",
                default / 1e6,
                rate(default) / 4.0,
                default / native
            );
        }
    }
    Ok(())
}
