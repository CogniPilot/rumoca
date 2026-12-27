// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Optional independent per-world controls and outputs for the chained replay.

use super::super::{
    CallPrecision, median_ns, policy_actor::build_signals, policy_fixture::stage_policy_updates,
};
use super::{DOFS, Format, NewtonInitArgs, checked, collision_trace, read_field, write_field};
use crate::benchmark_cmd::training_drift::record_initial_policy;
use anyhow::{Context, Result, ensure};
use std::{
    fs::{self, File},
    path::{Path, PathBuf},
    process::Command,
};
use zip::ZipArchive;

const ACTIONS: usize = 29;
const FEATURES: usize = 32;
const DECIMATION: usize = 4;

pub(super) fn mjlab_args(args: &NewtonInitArgs) -> Result<NewtonInitArgs> {
    let mut resolved = args.clone();
    let [build, capture, library] = resolved.training.mjlab_update.as_mut_slice() else {
        anyhow::bail!("expected --mjlab-update BUILD CAPTURE CUBLAS_LT");
    };
    *build = build.canonicalize().context("locate MJLab policy build")?;
    *capture = capture.canonicalize().context("locate MJLab capture")?;
    *library = library.canonicalize().context("locate cuBLASLt library")?;
    ensure!(
        build.is_dir() && library.is_file(),
        "invalid MJLab build or cuBLASLt library"
    );
    let bytes = fs::read(capture.join("worlds.bin")).context("read MJLab capture world count")?;
    let worlds = u32::from_le_bytes(
        bytes
            .as_slice()
            .try_into()
            .context("invalid MJLab worlds.bin")?,
    );
    ensure!(
        (4..=32).contains(&worlds),
        "expected 4 to 32 MJLab worlds, found {worlds}"
    );
    resolved.training.rollout_worlds = worlds;
    resolved.training.rollout_decisions = 24;
    if let Some(dir) = &args.training.mjlab_check_sampling
        && dir.join("seed.bin").try_exists()?
    {
        ensure!(
            args.training.mjlab_live_worlds.is_some(),
            "seeded trials require --mjlab-live-worlds"
        );
        record_initial_policy(dir)?;
    }
    Ok(resolved)
}

pub(super) fn build_mjlab_signals(root: &Path, args: &NewtonInitArgs, output: &Path) -> Result<()> {
    if let Some(measured) = &args.training.mjlab_measured_build {
        return super::frozen::stage_signals(measured, output);
    }
    if !args.training.mjlab_update.is_empty() {
        // MJLab's captured Modelica task has f64 signal ports but f32 typed
        // function calls, including the body velocity and gravity rotations.
        build_signals(
            root,
            &args.device,
            &output.join("signals"),
            CallPrecision::Binary32Wide,
        )?;
    }
    Ok(())
}

pub(super) fn stage_mjlab_limits(target: &Path) -> Result<()> {
    ensure!(
        fs::read(target.join("implicitfast.bin"))? == [1],
        "--mjlab-update requires a 4.1 implicitfast trace"
    );
    // The flat velocity preset has smaller Newton and line-search limits than the XML.
    fs::write(target.join("iteration_limit.bin"), 10_i64.to_le_bytes())?;
    fs::write(
        target.join("line_iteration_limit.bin"),
        20_i64.to_le_bytes(),
    )?;
    Ok(())
}

pub(super) fn validate(args: &NewtonInitArgs) -> Result<()> {
    if let Some(measured) = &args.training.mjlab_measured_build {
        ensure!(
            measured.is_dir() && args.trace.len() == 1 && args.compare_warp.is_empty(),
            "measured diagnostics require one trace and an existing build"
        );
    }
    if let Some(output) = &args.training.mjlab_record_live {
        ensure!(
            args.training.mjlab_samples == Some(1) && !output.try_exists()?,
            "live diagnostics require one sample and a new recording directory"
        );
    }
    ensure!(
        matches!(args.training.rollout_decisions, 6 | 24),
        "expected 6 or 24 decisions per rollout"
    );
    if let Some(epochs) = args.training.ppo_epochs {
        ensure!(
            u64::from(epochs) * u64::from(args.training.training_updates) <= i32::MAX as u64,
            "the final PPO epoch exceeds the Adam iteration range"
        );
    }
    if args.training.training_updates > 1 {
        ensure!(
            args.training.mjlab_update.is_empty(),
            "use --mjlab-updates for continuous MJLab training, not --training-updates"
        );
        ensure!(
            !args.compare_atomic_scatter,
            "atomic scatter comparison requires a single PPO update"
        );
        ensure!(
            args.training.ppo_epochs.is_some(),
            "multiple --training-updates require --ppo-epochs"
        );
        ensure!(
            args.training.rollout_samples.is_some(),
            "multiple --training-updates require --rollout-samples"
        );
        ensure!(
            !args.compare_warp_default,
            "multiple --training-updates cannot use --compare-warp-default"
        );
    }
    Ok(())
}

/// Never benchmark a prefix of a longer archive, even in a legacy replay.
pub(super) fn check_update_count(zip: &mut ZipArchive<File>, updates: u32) -> Result<()> {
    if zip.index_for_name("training_updates.npy").is_some() {
        let count = read_field(zip, "training_updates", Format::I64, &[])?;
        ensure!(
            count == i64::from(updates).to_le_bytes(),
            "wrong training update count in reference, expected {updates}"
        );
    } else {
        ensure!(updates == 1, "missing training_updates in reference");
    }
    for name in zip.file_names().filter_map(|n| n.strip_prefix("update_")) {
        let (index, _) = name.split_once('_').context("invalid update field")?;
        let number: u32 = index.parse().context("invalid update index")?;
        ensure!(
            (1..updates).contains(&number) && index == number.to_string(),
            "unexpected reference field update_{name} for {updates} updates"
        );
    }
    for index in 1..updates {
        ensure!(
            zip.index_for_name(&format!("update_{index}_batch_ctrl.npy"))
                .is_some(),
            "missing controls for training update {index}"
        );
    }
    Ok(())
}

/// Keep the oracle's runtime, CUDA modules and device allocations out of the native process.
pub(super) fn reference(
    root: &Path,
    output: &Path,
    args: &NewtonInitArgs,
) -> Result<Option<PathBuf>> {
    let [python, xml] = args.compare_warp.as_slice() else {
        return Ok(None);
    };
    let samples = args
        .training
        .rollout_samples
        .context("expected --rollout-samples")?;
    let trace = output.join("reference.npz");
    let mut command = Command::new(python);
    command
        .arg(root.join("examples/benchmarks/agibot_speed/warp_newton.py"))
        .arg(xml)
        .arg("collision")
        .arg(&trace)
        .arg("--worlds")
        .arg(args.training.rollout_worlds.to_string())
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
    if args.compare_warp_ordered {
        command.arg("--time-ordered");
    }
    if let Some(build) = &args.training.policy_build {
        stage_policy_updates(
            output,
            ACTIONS,
            args.training.rollout_worlds as usize,
            args.training.training_updates,
            args.training.rollout_decisions as usize,
        )?;
        command
            .arg("--rollout-decisions")
            .arg(args.training.rollout_decisions.to_string());
        command.arg("--policy-build").arg(build);
        if let Some(epochs) = args.training.ppo_epochs {
            command.arg("--ppo-epochs").arg(epochs.to_string());
            command
                .arg("--training-updates")
                .arg(args.training.training_updates.to_string());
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
    let decisions = args.training.rollout_decisions as usize;
    if decisions != 6 {
        fs::write(
            target.join("rollout_decisions.bin"),
            args.training.rollout_decisions.to_le_bytes(),
        )?;
    }
    stage_initial_slots(zip, target, args.training.rollout_worlds as usize)?;
    stage_force_transpose_threads(zip, target, !args.compare_warp.is_empty())?;
    if !args.training.mjlab_update.is_empty() {
        return stage_mjlab_signals(
            zip,
            target,
            &args.device.output,
            args.training.rollout_worlds as usize,
        );
    }
    if !zip.file_names().any(|name| name == "batch_ctrl.npy") {
        ensure!(
            !args.warp_gradient,
            "--warp-gradient requires a batch trace with initial and final gradients"
        );
        ensure!(
            args.training.policy_build.is_none(),
            "policy comparison needs independent controls"
        );
        ensure!(
            args.training.rollout_samples.is_none(),
            "timing requires --rollout-batch capture"
        );
        return Ok(());
    }
    if let Some(build) = &args.training.policy_build {
        stage_policy(zip, target, build)?;
        if let Some(epochs) = args.training.ppo_epochs {
            stage_update(zip, target, build, epochs, decisions)?;
        }
    }
    if let Some(samples) = args.training.rollout_samples {
        fs::write(target.join("rollout_samples.bin"), samples.to_le_bytes())?;
        if !args.compare_warp.is_empty() {
            write_field(zip, target, "warp_ns", Format::U64, &[samples as usize])?;
            if args.compare_warp_ordered {
                write_field(
                    zip,
                    target,
                    "warp_ordered_ns",
                    Format::U64,
                    &[samples as usize],
                )?;
            }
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
    let attachments = collision_trace::has_attachments(zip)?;
    if args.training.training_updates > 1 {
        ensure!(
            attachments,
            "multiple training updates require batch site and light outputs"
        );
        fs::write(
            target.join("training_updates.bin"),
            i64::from(args.training.training_updates).to_le_bytes(),
        )?;
    }
    // Earlier record-based comparisons did not retain these solver boundaries.
    // The local reduction always needs a direct witness for both passes.
    let captured_gradients = has_gradient_trace(zip);
    ensure!(
        !args.warp_gradient || captured_gradients,
        "recapture with --compare-warp to verify --warp-gradient on a trace with solver gradients"
    );
    for index in 0..args.training.training_updates {
        let mut episode = Episode::new(
            zip,
            target,
            index,
            args.training.rollout_worlds as usize,
            decisions,
        )?;
        episode.stage_batch(attachments)?;
        if captured_gradients {
            episode.stage_gradients()?;
        }
        if args.training.policy_build.is_some() {
            episode.stage_policy(args.training.ppo_epochs.is_some())?;
        }
    }
    Ok(())
}

pub(super) fn check_horizon(zip: &mut ZipArchive<File>, decisions: usize) -> Result<()> {
    if zip.index_for_name("rollout_decisions.npy").is_some() {
        let count = read_field(zip, "rollout_decisions", Format::I64, &[])?;
        ensure!(
            count == (decisions as i64).to_le_bytes(),
            "wrong policy horizon in reference, expected {decisions} decisions"
        );
    } else {
        ensure!(decisions == 6, "missing rollout_decisions in reference");
    }
    Ok(())
}

fn stage_initial_slots(zip: &mut ZipArchive<File>, target: &Path, worlds: usize) -> Result<()> {
    // Older 24-world archives predate this occupancy-dependent launch parameter.
    if worlds != super::DEFAULT_WORLDS || zip.index_for_name("initial_hessian_slots.npy").is_some()
    {
        write_field(zip, target, "initial_hessian_slots", Format::I64, &[])?;
    }
    Ok(())
}

fn stage_force_transpose_threads(
    zip: &mut ZipArchive<File>,
    target: &Path,
    live: bool,
) -> Result<()> {
    // Only archived runs may fall back to the original full-width tile.
    if live || zip.index_for_name("force_transpose_threads.npy").is_some() {
        write_field(zip, target, "force_transpose_threads", Format::I64, &[])?;
    }
    Ok(())
}

fn has_gradient_trace(zip: &ZipArchive<File>) -> bool {
    zip.file_names().any(|name| {
        name.ends_with("batch_initial_grad.npy")
            || name.ends_with("batch_initial_grad_dot.npy")
            || name.ends_with("batch_final_grad.npy")
            || name.ends_with("batch_final_grad_dot.npy")
    })
}

struct Episode<'a> {
    zip: &'a mut ZipArchive<File>,
    target: PathBuf,
    prefix: String,
    worlds: usize,
    decisions: usize,
}

impl<'a> Episode<'a> {
    fn new(
        zip: &'a mut ZipArchive<File>,
        target: &Path,
        index: u32,
        worlds: usize,
        decisions: usize,
    ) -> Result<Self> {
        let (target, prefix) = if index == 0 {
            (target.to_path_buf(), String::new())
        } else {
            let directory = target.join(format!("update_{index}"));
            fs::create_dir(&directory)?;
            (directory, format!("update_{index}_"))
        };
        Ok(Self {
            zip,
            target,
            prefix,
            worlds,
            decisions,
        })
    }

    fn field(&mut self, name: &str, storage: Format, shape: &[usize]) -> Result<()> {
        let key = format!("{}{name}", self.prefix);
        let bytes = read_field(self.zip, &key, storage, shape)?;
        if name == "batch_euler_output_overflow" {
            let (flags, _) = bytes.as_chunks::<4>();
            if let Some(index) = flags.iter().position(|&word| word != [0; 4]) {
                anyhow::bail!(
                    "{key} contains overflow at substep {}, world {}",
                    index / self.worlds,
                    index % self.worlds
                );
            }
        }
        fs::write(self.target.join(format!("{name}.bin")), bytes)?;
        Ok(())
    }

    fn stage_batch(&mut self, attachments: bool) -> Result<()> {
        use Format::{F32, I32};
        if attachments {
            for (name, width) in collision_trace::ATTACHMENT_OUTPUTS {
                self.field(
                    &format!("batch_{name}"),
                    F32,
                    &[self.decisions * DECIMATION, self.worlds, width],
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
            let shape = [self.decisions * DECIMATION, self.worlds, width];
            let rank = if width == 1 { 2 } else { 3 };
            self.field(&format!("batch_{name}"), storage, &shape[..rank])?;
        }
        Ok(())
    }

    fn stage_gradients(&mut self) -> Result<()> {
        for phase in ["initial", "final"] {
            self.field(
                &format!("batch_{phase}_grad"),
                Format::F32,
                &[self.decisions * DECIMATION, self.worlds, DOFS],
            )?;
            self.field(
                &format!("batch_{phase}_grad_dot"),
                Format::F32,
                &[self.decisions * DECIMATION, self.worlds],
            )?;
        }
        Ok(())
    }

    fn stage_policy(&mut self, ppo: bool) -> Result<()> {
        let worlds = self.worlds;
        for (name, shape) in [
            ("policy_noise", &[self.decisions, worlds, ACTIONS][..]),
            ("policy_observation", &[self.decisions, worlds, FEATURES]),
            ("policy_action", &[self.decisions, worlds, ACTIONS]),
            ("policy_reward", &[self.decisions, worlds]),
            ("policy_terminal", &[self.decisions, worlds]),
        ] {
            self.field(name, Format::F64, shape)?;
        }
        if ppo {
            for name in ["ppo_weights", "ppo_first", "ppo_second"] {
                self.field(name, Format::F64, &[ACTIONS + 1, FEATURES])?;
            }
        }
        Ok(())
    }
}

fn stage_update(
    zip: &mut ZipArchive<File>,
    target: &Path,
    build: &Path,
    epochs: u32,
    decisions: usize,
) -> Result<()> {
    let directory = if decisions == 24 {
        "update24"
    } else {
        "update"
    };
    fs::copy(
        build.join(directory).join("policy_update.cubin"),
        target.join("policy_update.cubin"),
    )?;
    write_field(zip, target, "ppo_epochs", Format::I64, &[])?;
    ensure!(
        fs::read(target.join("ppo_epochs.bin"))? == i64::from(epochs).to_le_bytes(),
        "wrong PPO epoch count in reference"
    );
    Ok(())
}

fn stage_policy(zip: &mut ZipArchive<File>, target: &Path, build: &Path) -> Result<()> {
    stage_signals(target, build)?;
    fs::copy(
        build.join("policy_actor.cubin"),
        target.join("policy_actor.cubin"),
    )?;
    write_field(
        zip,
        target,
        "policy_weights",
        Format::F64,
        &[ACTIONS, FEATURES],
    )
}

fn stage_mjlab_signals(
    zip: &mut ZipArchive<File>,
    target: &Path,
    build: &Path,
    worlds: usize,
) -> Result<()> {
    // Check the model archive's batch extent without installing 4.1 controls,
    // trajectories, or the hosted linear actor in the MJLab replay.
    read_field(
        zip,
        "batch_ctrl",
        Format::F32,
        &[24 * DECIMATION, worlds, 31],
    )?;
    stage_signals(target, build)
}

fn stage_signals(target: &Path, build: &Path) -> Result<()> {
    let signals = build.join("signals");
    for name in ["policy_signals.cubin", "policy_signals_bridge.cubin"] {
        fs::copy(signals.join(name), target.join(name))?;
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
    Ok(())
}

fn rates(worlds: u32, updates: u32, decisions: u32, duration_ns: f64) -> (f64, f64) {
    let transitions =
        f64::from(updates) * f64::from(worlds) * f64::from(decisions) * 1e9 / duration_ns;
    (transitions * DECIMATION as f64, transitions)
}

pub(super) fn report(target: &Path, samples: u32, args: &NewtonInitArgs) -> Result<()> {
    let native = median_ns(&fs::read(target.join("native_ns.bin"))?, samples)?;
    let worlds = args.training.rollout_worlds;
    let updates = args.training.training_updates;
    let decisions = args.training.rollout_decisions;
    let ticks = decisions as usize * DECIMATION;
    let (steps, transitions) = rates(worlds, updates, decisions, native);
    let workload = match (
        args.training.ppo_epochs,
        args.training.policy_build.is_some(),
    ) {
        (Some(epochs), _) if updates > 1 => {
            format!("Hosted linear training, {updates} updates × {epochs} full-batch PPO epochs")
        }
        (Some(epochs), _) => format!("Hosted linear training, {epochs} full-batch PPO epochs"),
        (None, true) => String::from("Closed-loop rollout (no PPO)"),
        (None, false) => String::from("Physics only (no PPO)"),
    };
    println!(
        "{workload}, {worlds} worlds × {ticks} substeps per rollout, {samples} samples, median submit + sync: Rumoca deterministic reductions {:.3} ms, {steps:.2} world-steps/s",
        native / 1e6,
    );
    if args.training.policy_build.is_some() && args.compare_warp.is_empty() {
        println!("Rumoca {transitions:.2} policy transitions/s");
    }
    if args.compare_atomic_scatter {
        let atomic = median_ns(&fs::read(target.join("atomic_ns.bin"))?, samples)?;
        println!(
            "Rumoca nondeterministic reductions (throughput only): {:.3} ms, {:.2} policy transitions/s, vs deterministic {:.4}×",
            atomic / 1e6,
            rates(worlds, updates, decisions, atomic).1,
            native / atomic
        );
        if args.compare_warp_default {
            let default = median_ns(&fs::read(target.join("warp_default_ns.bin"))?, samples)?;
            println!(
                "Rumoca nondeterministic reductions / default Warp throughput {:.4}×",
                default / atomic
            );
        }
    }
    if !args.compare_warp.is_empty() {
        let reference = median_ns(&fs::read(target.join("warp_ns.bin"))?, samples)?;
        let (ref_steps, ref_transitions) = rates(worlds, updates, decisions, reference);
        println!(
            "MuJoCo Warp 4.1.0 deterministic ALL {:.3} ms, {ref_steps:.2} world-steps/s, Rumoca/Warp throughput {:.4}×",
            reference / 1e6,
            reference / native
        );
        if args.training.policy_build.is_some() {
            println!(
                "{workload} policy transitions/s: Rumoca {transitions:.2}, Warp {ref_transitions:.2}"
            );
        }
        if args.compare_warp_default {
            let default = median_ns(&fs::read(target.join("warp_default_ns.bin"))?, samples)?;
            if args.compare_warp_ordered {
                let ordered = median_ns(&fs::read(target.join("warp_ordered_ns.bin"))?, samples)?;
                println!(
                    "Warp CONTACTS | CONSTRAINT only: {:.3} ms, {:.2} policy transitions/s, throughput vs ALL {:.4}×, vs NONE {:.4}×",
                    ordered / 1e6,
                    rates(worlds, updates, decisions, ordered).1,
                    reference / ordered,
                    default / ordered,
                );
            }
            println!(
                "Warp default (nondeterministic NONE, throughput only): {:.3} ms, {:.2} policy transitions/s, Rumoca deterministic / Warp default {:.4}×",
                default / 1e6,
                rates(worlds, updates, decisions, default).1,
                default / native
            );
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Write;
    use zip::{ZipWriter, write::SimpleFileOptions};

    fn put(
        writer: &mut ZipWriter<File>,
        key: &str,
        storage: &str,
        shape: &str,
        bytes: &[u8],
    ) -> Result<()> {
        writer.start_file(format!("{key}.npy"), SimpleFileOptions::default())?;
        let header =
            format!("{{'descr': '{storage}', 'fortran_order': False, 'shape': ({shape}), }}\n");
        writer.write_all(b"\x93NUMPY\x01\x00")?;
        writer.write_all(&u16::try_from(header.len())?.to_le_bytes())?;
        writer.write_all(header.as_bytes())?;
        writer.write_all(bytes)?;
        Ok(())
    }

    fn archive(updates: Option<i64>, fields: &[&str]) -> Result<ZipArchive<File>> {
        let mut writer = ZipWriter::new(tempfile::tempfile()?);
        if let Some(count) = updates {
            put(
                &mut writer,
                "training_updates",
                "<i8",
                "",
                &count.to_le_bytes(),
            )?;
        }
        for field in fields {
            put(
                &mut writer,
                field,
                "<f4",
                "24, 24, 12",
                &vec![7; 24 * 24 * 12 * 4],
            )?;
        }
        Ok(ZipArchive::new(writer.finish()?)?)
    }

    #[test]
    fn mjlab_stages_only_signal_modules_at_the_captured_width() -> Result<()> {
        let build = tempfile::tempdir()?;
        let signals = build.path().join("signals");
        fs::create_dir_all(signals.join("generated"))?;
        for name in ["policy_signals.cubin", "policy_signals_bridge.cubin"] {
            fs::write(signals.join(name), name)?;
        }
        fs::write(
            signals.join("generated/policy_signals_layout.toml"),
            "y_stride=65\np_stride=80\nworkspace=472\nobservation=0\naction=0\nmotorEffort=32\ntrainingReward=61\nterminal=62\ncommand=29\nstandingPosition=32\n",
        )?;
        let target = tempfile::tempdir()?;
        let directory = target.path();
        let mut writer = ZipWriter::new(tempfile::tempfile()?);
        put(
            &mut writer,
            "batch_ctrl",
            "<f4",
            "96, 4, 31",
            &vec![0; 96 * 4 * 31 * 4],
        )?;
        let mut archive = ZipArchive::new(writer.finish()?)?;
        assert!(stage_mjlab_signals(&mut archive, directory, build.path(), 8).is_err());
        assert!(!directory.join("policy_layout.bin").exists());
        stage_mjlab_signals(&mut archive, directory, build.path(), 4)?;
        let layout = fs::read(directory.join("policy_layout.bin"))?;
        assert_eq!(layout.len(), 40);
        assert_eq!(layout[8..12], 472_u32.to_le_bytes());
        assert!(directory.join("policy_signals.cubin").is_file());
        assert!(directory.join("policy_signals_bridge.cubin").is_file());
        for name in ["policy_actor.cubin", "batch_ctrl.bin", "policy_weights.bin"] {
            assert!(!directory.join(name).exists());
        }
        Ok(())
    }

    #[test]
    fn archive_horizon_is_not_inferred_from_world_count() -> Result<()> {
        let mut legacy = archive(None, &[])?;
        check_horizon(&mut legacy, 6)?;
        assert!(check_horizon(&mut legacy, 24).is_err());
        let mut writer = ZipWriter::new(tempfile::tempfile()?);
        put(
            &mut writer,
            "rollout_decisions",
            "<i8",
            "",
            &24_i64.to_le_bytes(),
        )?;
        let mut input = ZipArchive::new(writer.finish()?)?;
        check_horizon(&mut input, 24)?;
        assert!(check_horizon(&mut input, 6).is_err());
        Ok(())
    }

    #[test]
    fn initial_slots_are_required_for_nonlegacy_batch_sizes() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let path = directory.path().join("initial_hessian_slots.bin");
        let mut legacy = archive(None, &[])?;
        stage_initial_slots(&mut legacy, directory.path(), 24)?;
        assert!(!path.exists());
        assert!(stage_initial_slots(&mut legacy, directory.path(), 4).is_err());
        let mut writer = ZipWriter::new(tempfile::tempfile()?);
        let slots = 48_i64.to_le_bytes();
        put(&mut writer, "initial_hessian_slots", "<i8", "", &slots)?;
        let mut captured = ZipArchive::new(writer.finish()?)?;
        stage_initial_slots(&mut captured, directory.path(), 4)?;
        assert_eq!(fs::read(path)?, slots);
        Ok(())
    }

    #[test]
    fn force_transpose_threads_are_required_for_live_comparisons() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let path = directory.path().join("force_transpose_threads.bin");
        let mut legacy = archive(None, &[])?;
        stage_force_transpose_threads(&mut legacy, directory.path(), false)?;
        assert!(!path.exists());
        assert!(stage_force_transpose_threads(&mut legacy, directory.path(), true).is_err());
        for live in [false, true] {
            let mut writer = ZipWriter::new(tempfile::tempfile()?);
            let threads = 192_i64.to_le_bytes();
            put(&mut writer, "force_transpose_threads", "<i8", "", &threads)?;
            let mut captured = ZipArchive::new(writer.finish()?)?;
            stage_force_transpose_threads(&mut captured, directory.path(), live)?;
            assert_eq!(fs::read(&path)?, threads);
            fs::remove_file(&path)?;
        }
        Ok(())
    }

    #[test]
    fn archive_must_have_exactly_the_requested_updates() -> Result<()> {
        let mut legacy = archive(None, &[])?;
        check_update_count(&mut legacy, 1)?;
        assert!(check_update_count(&mut legacy, 2).is_err());
        let mut two = archive(Some(2), &["update_1_batch_ctrl"])?;
        check_update_count(&mut two, 2)?;
        assert!(check_update_count(&mut two, 1).is_err());
        assert!(check_update_count(&mut two, 3).is_err());
        let mut missing = archive(Some(3), &["update_2_batch_ctrl"])?;
        assert!(check_update_count(&mut missing, 3).is_err());
        let mut orphan = archive(None, &["update_1_ppo_first"])?;
        assert!(check_update_count(&mut orphan, 1).is_err());
        let mut extra = archive(Some(2), &["update_1_batch_ctrl", "update_2_policy_noise"])?;
        assert!(check_update_count(&mut extra, 2).is_err());
        Ok(())
    }

    #[test]
    fn prefixed_attachments_use_the_same_shapes_and_cannot_fall_back_to_update_zero() -> Result<()>
    {
        let mut input = archive(Some(2), &["batch_site_xquat", "update_1_batch_site_xpos"])?;
        let target = tempfile::tempdir()?;
        let mut episode = Episode::new(&mut input, target.path(), 1, 24, 6)?;
        let missing = episode.stage_batch(true).unwrap_err();
        assert!(missing.to_string().contains("update_1_batch_site_xquat"));
        let file = target.path().join("update_1/batch_site_xpos.bin");
        assert_eq!(fs::read(file)?, vec![7; 24 * 24 * 12 * 4]);
        assert!(!target.path().join("batch_site_xpos.bin").exists());
        assert!(
            episode
                .field("batch_site_xpos", Format::F32, &[24, 12])
                .is_err()
        );
        assert!(
            episode
                .field("batch_site_xpos", Format::F64, &[24, 24, 12])
                .is_err()
        );
        Ok(())
    }

    #[test]
    fn reject_overflow_in_any_world_of_later_updates() -> Result<()> {
        let mut writer = ZipWriter::new(tempfile::tempfile()?);
        let name = "batch_euler_output_overflow";
        let mut flags = [0; 24 * 5 * 4];
        put(&mut writer, name, "<i4", "24, 5", &flags)?;
        flags[(23 * 5 + 4) * 4 + 2] = 1;
        let key = format!("update_1_{name}");
        put(&mut writer, &key, "<i4", "24, 5", &flags)?;
        let mut input = ZipArchive::new(writer.finish()?)?;
        let target = tempfile::tempdir()?;
        Episode::new(&mut input, target.path(), 0, 5, 6)?.field(name, Format::I32, &[24, 5])?;
        let mut later = Episode::new(&mut input, target.path(), 1, 5, 6)?;
        let error = later.field(name, Format::I32, &[24, 5]).unwrap_err();
        assert!(error.to_string().contains(&key));
        assert!(error.to_string().contains("substep 23, world 4"));
        assert!(!later.target.join(format!("{name}.bin")).exists());
        Ok(())
    }

    #[test]
    fn incomplete_gradients_cannot_skip_the_stage_check() -> Result<()> {
        let legacy = archive(None, &["initial_grad_dot"])?;
        assert!(!has_gradient_trace(&legacy));
        let mut partial = archive(Some(2), &["update_1_batch_final_grad_dot"])?;
        assert!(has_gradient_trace(&partial));
        let target = tempfile::tempdir()?;
        let mut episode = Episode::new(&mut partial, target.path(), 1, 24, 6)?;
        let error = episode.stage_gradients().unwrap_err();
        assert!(error.to_string().contains("update_1_batch_initial_grad"));
        Ok(())
    }

    #[test]
    fn batch_shapes_separate_worlds_from_ticks_and_decisions() -> Result<()> {
        let mut writer = ZipWriter::new(tempfile::tempfile()?);
        for (name, width) in [
            ("batch_ctrl", 31),
            ("batch_site_xpos", 12),
            ("batch_initial_grad", 61),
            ("batch_final_grad", 61),
        ] {
            put(
                &mut writer,
                name,
                "<f4",
                &format!("24, 5, {width}"),
                &vec![0; 24 * 5 * width * 4],
            )?;
        }
        for name in ["batch_initial_grad_dot", "batch_final_grad_dot"] {
            put(&mut writer, name, "<f4", "24, 5", &[0; 24 * 5 * 4])?;
        }
        for (name, width) in [
            ("policy_noise", 29),
            ("policy_observation", 32),
            ("policy_action", 29),
        ] {
            put(
                &mut writer,
                name,
                "<f8",
                &format!("6, 5, {width}"),
                &vec![0; 6 * 5 * width * 8],
            )?;
        }
        for name in ["policy_reward", "policy_terminal"] {
            put(&mut writer, name, "<f8", "6, 5", &[0; 6 * 5 * 8])?;
        }
        let mut input = ZipArchive::new(writer.finish()?)?;
        let target = tempfile::tempdir()?;
        let mut episode = Episode::new(&mut input, target.path(), 0, 5, 6)?;
        episode.stage_gradients()?;
        episode.stage_policy(false)?;
        // Only the first field of each batch group is included above.
        let missing = episode.stage_batch(false).unwrap_err();
        assert!(missing.to_string().contains("batch_contact_count"));
        let missing = episode.stage_batch(true).unwrap_err();
        assert!(missing.to_string().contains("batch_site_xquat"));
        let mut wrong = Episode::new(&mut input, target.path(), 0, 24, 6)?;
        assert!(wrong.stage_policy(false).is_err());
        assert!(wrong.stage_gradients().is_err());
        assert!(wrong.stage_batch(false).is_err());
        let mut longer = Episode::new(&mut input, target.path(), 0, 5, 24)?;
        assert!(longer.stage_policy(false).is_err());
        assert!(longer.stage_gradients().is_err());
        assert!(longer.stage_batch(false).is_err());
        Ok(())
    }

    #[test]
    fn throughput_counts_each_rollout_once_per_update() {
        assert_eq!(rates(4, 2, 24, 1e9), (768.0, 192.0));
        assert_eq!(rates(24, 1, 6, 1e9), (576.0, 144.0));
        assert_eq!(rates(24, 3, 6, 1e9), (1728.0, 432.0));
        assert_eq!(rates(4, 3, 6, 1e9), (288.0, 72.0));
        assert_eq!(rates(8192, 1, 6, 1e9), (196608.0, 49152.0));
    }
}
