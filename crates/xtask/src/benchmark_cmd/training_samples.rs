// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Reduce complete live PPO runs. These ratios compare medians of separately
//! collected samples. They do not pair same-index draws from different runs.

mod inputs;
pub(crate) mod study;

use super::gradient_widths::GradientWidths;
pub(super) use inputs::{record_task, time_arm};

use anyhow::{Context, Result, ensure};
use serde_json::Value;
use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
};

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct Args {
    /// One native AgiBot log, or a combined MicroDuck capture/replay log.
    log: PathBuf,
    /// Matching default MJLab 4.1 log for AgiBot only.
    #[arg(long)]
    mjlab: Option<PathBuf>,
    #[arg(long, value_parser = clap::value_parser!(u32).range(1..=8192))]
    worlds: u32,
    #[arg(long, default_value_t = 5, value_parser = clap::value_parser!(u32).range(5..))]
    samples: u32,
    /// Require matched initialization, scheduling and the task's validation controls.
    #[arg(long)]
    matched: bool,
    /// Expected fixture seed in every arm. Defaults to 17 for MicroDuck and 42 for AgiBot.
    #[arg(long, requires = "matched")]
    seed: Option<u32>,
    /// Log for a second fresh process block with Rumoca first. Supply the Warp-first block first.
    #[arg(long, requires = "matched")]
    reverse_log: Option<PathBuf>,
    /// MJLab process following the Rumoca-first AgiBot block.
    #[arg(long, requires_all = ["reverse_log","mjlab"])]
    reverse_mjlab: Option<PathBuf>,
}

#[derive(Default)]
struct Group {
    health: BTreeMap<&'static str, Vec<inputs::Health>>,
    policy: Option<[String; 2]>,
    deployment: BTreeMap<String, String>,
    order: Option<inputs::Order>,
    device: Option<String>,
    gradient: Option<GradientWidths>,
    ordered: Vec<f64>,
    native: Vec<f64>,
    warp: Vec<f64>,
    warp_all: Vec<f64>,
}

type Fields<'a> = BTreeMap<&'a str, &'a str>;

pub(super) fn record(line: &str) -> Result<Fields<'_>> {
    let mut fields = Fields::new();
    for word in line.split_ascii_whitespace().skip(1) {
        let (key, value) = word.split_once('=').context("missing key=value field")?;
        ensure!(fields.insert(key, value).is_none(), "duplicate {key}");
    }
    Ok(fields)
}

pub(super) fn number(fields: &Fields<'_>, key: &str) -> Result<u64> {
    Ok(fields
        .get(key)
        .with_context(|| format!("missing {key}"))?
        .parse()?)
}

pub(super) fn append(target: &mut Vec<f64>, sample: u64, seconds: f64) -> Result<()> {
    ensure!(
        sample == target.len() as u64 + 1,
        "missing or repeated sample {sample}"
    );
    ensure!(seconds.is_finite() && seconds > 0., "invalid duration");
    target.push(seconds);
    Ok(())
}

fn checked_update(sample: &Value, worlds: u64) -> Result<f64> {
    let complete = sample["rollout_and_update_seconds"]
        .as_array()
        .is_some_and(|updates| {
            updates.len() == 2
                && updates.iter().all(|u| {
                    u.as_array().is_some_and(|pair| {
                        pair.len() == 2 && pair.iter().all(|t| t.as_f64().is_some_and(|s| s > 0.))
                    })
                })
        });
    ensure!(
        sample["transitions"] == worlds * 48
            && sample.get("phase_device_interval_ms").is_none()
            && sample
                .get("worlds_with_iteration_flags")
                .or_else(|| sample.get("worlds_at_iteration_limit_on_last_step"))
                .and_then(Value::as_u64)
                .is_some_and(|n| n <= worlds)
            && complete,
        "incomplete, unchecked or profiled MJLab updates"
    );
    for network in ["actor", "critic"] {
        ensure!(
            sample["weight_change"][network]
                .as_f64()
                .is_some_and(|x| x > 0.),
            "MJLab {network} did not update"
        );
    }
    sample["training_wall_seconds"]
        .as_f64()
        .context("invalid training time")
}

fn check_training_configuration(run: &Value, native: &str) -> Result<()> {
    use serde_json::json;
    let policy = &run["policy"];
    let algorithm = &policy["algorithm"];
    ensure!(
        run["preallocate_adam"] == true
            && run["simulator"] == "MJLab Warp 4.1 compatibility"
            && run["physics"]["tolerance"] == 1e-8
            && run["physics"]["ls_tolerance"] == 0.01
            && run["physics"]["ccd_iterations"] == 50
            && run["physics"]["gravity"] == json!([0.0, 0.0, -9.81])
            && run["physics"]["impratio"] == 1.0
            && run["physics"]["jacobian"] == "auto"
            && run["physics"]["disableflags"] == json!([])
            && run["physics"]["enableflags"] == json!([]),
        "expected preallocated Adam and SONIC 089 physics"
    );
    for name in ["actor", "critic"] {
        ensure!(
            policy[name]["hidden_dims"] == json!([512, 256, 128])
                && policy[name]["activation"] == "elu"
                && policy[name]["obs_normalization"] == true
                && policy["obs_groups"][name] == json!(["policy"]),
            "unexpected {name} configuration"
        );
    }
    ensure!(
        algorithm["optimizer"] == "adam"
            && algorithm["schedule"] == "adaptive"
            && algorithm["learning_rate"] == 0.001
            && algorithm["gamma"] == 0.99
            && algorithm["lam"] == 0.95
            && algorithm["max_grad_norm"] == 1.
            && algorithm["clip_param"] == 0.2
            && algorithm["entropy_coef"] == 0.01
            && algorithm["desired_kl"] == 0.01
            && algorithm["value_loss_coef"] == 1.
            && algorithm["use_clipped_value_loss"] == true
            && algorithm["normalize_advantage_per_mini_batch"] == false,
        "unexpected learner settings"
    );
    for step in 1..=2 {
        let draws = format!("MJLab update {step}: Gaussian draws and shuffle exact,");
        let learner = format!(
            "Update {step}: action samples, PPO inputs, loss metrics, normalizers, parameters, moments and LR exact"
        );
        ensure!(
            native.lines().any(|line| line.starts_with(&draws))
                && native.lines().any(|line| line == learner),
            "missing learner checks for update {step}"
        );
    }
    Ok(())
}

fn agibot(
    native: &str,
    reference: &str,
    worlds: u64,
    matched: bool,
    seed: Option<u32>,
) -> Result<Group> {
    let mut group = Group::default();
    for line in native
        .lines()
        .filter(|l| l.starts_with("rumoca_mjlab_sample "))
    {
        let f = record(line)?;
        ensure!(
            number(&f, "worlds")? == worlds
                && number(&f, "updates")? == 2
                && number(&f, "transitions")? == worlds * 48,
            "AgiBot requires two 24-decision updates"
        );
        let (label, target) = match f.get("mode").copied() {
            Some("deterministic") => ("rumoca_deterministic", &mut group.ordered),
            Some("nondeterministic") => ("rumoca_nondeterministic", &mut group.native),
            _ => anyhow::bail!("unknown native reduction mode"),
        };
        if seed.is_some() {
            group
                .health
                .entry(label)
                .or_default()
                .push(inputs::check_sample(&f, worlds)?);
        }
        append(
            target,
            number(&f, "sample")?,
            f.get("wall_seconds").context("no wall time")?.parse()?,
        )?;
    }
    // This is the external comparator's stdout, outside the compile path.
    let mut rows = reference.lines().filter(|l| l.starts_with("{\"worlds\""));
    let run: Value = serde_json::from_str(rows.next().context("no MJLab result")?)?;
    let policy = &run["policy"];
    ensure!(
        rows.next().is_none()
            && run["worlds"] == worlds
            && run["measurement"] == "rollout and PPO"
            && run["steps_per_env"] == 24
            && run["decision_seconds"] == 0.02
            && run["physics"]["timestep"] == 0.005
            && run["physics"]["solver"] == "newton"
            && run["physics"]["integrator"] == "implicitfast"
            && run["physics"]["cone"] == "pyramidal"
            && run["physics"]["iterations"] == 10
            && run["physics"]["ls_iterations"] == 20
            && run["mujoco_warp"] == "4.1.0"
            && run["rsl_rl"] == "5.5.2"
            && policy["seed"] == seed.unwrap_or(42)
            && policy["algorithm"]["class_name"] == "PPO"
            && policy["algorithm"]["num_learning_epochs"] == 5
            && policy["algorithm"]["num_mini_batches"] == 4,
        "unexpected MJLab settings"
    );
    if matched {
        check_training_configuration(&run, native)?;
        if seed.is_some() {
            group
                .health
                .insert("warp_default", inputs::check_reference(&run, worlds)?);
            group.deployment = inputs::deployment(native, reference)?;
        }
        group.device = run["device"].as_str().map(str::to_owned);
        group.policy = inputs::agibot(&run, native, worlds, seed)?;
        if group.policy.is_some() {
            group.order = Some(inputs::order(native, reference)?);
        }
    }
    for (i, sample) in run["samples"]
        .as_array()
        .context("missing MJLab samples")?
        .iter()
        .enumerate()
    {
        append(
            &mut group.warp,
            i as u64 + 1,
            checked_update(sample, worlds)?,
        )?;
    }
    Ok(group)
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
struct Capture {
    submissions: u64,
    gradient: GradientWidths,
}

fn microduck_capture(log: &str, worlds: u64, seed: u32) -> Result<Capture> {
    let first = log
        .lines()
        .find(|l| l.starts_with("microduck_sample_v1\t"))
        .context("missing MicroDuck timings")?;
    if record(first)?.get("engine") == Some(&"rumoca") {
        let proof = log
            .lines()
            .find(|l| l.starts_with("microduck_order_v1\t"))
            .context("missing comparison against the fresh Warp trace")?;
        let fields = record(proof)?;
        ensure!(
            fields.get("first") == Some(&"rumoca") && number(&fields, "verified_files")? > 0,
            "invalid native-first comparison"
        );
    }
    let mut captures = log
        .lines()
        .filter(|l| l.starts_with("microduck_capture_v1\t"));
    let line = captures.next().context("missing MicroDuck capture")?;
    let mut f = Fields::new();
    for field in line.split('\t').skip(1) {
        let (key, value) = field.split_once('=').context("missing capture field")?;
        ensure!(f.insert(key, value).is_none(), "duplicate {key}");
    }
    ensure!(
        captures.next().is_none()
            && number(&f, "worlds")? == worlds
            && number(&f, "seed")? == u64::from(seed)
            && number(&f, "features")? == 32
            && number(&f, "motors")? == 15
            && number(&f, "heads")? == 29
            && number(&f, "updates")? == 1
            && number(&f, "forward_refreshes")? == 5
            && f.get("mujoco") == Some(&"4.1.0")
            && f.get("mujoco-warp") == Some(&"4.1.0")
            && f.get("warp-lang") == Some(&"1.20.1")
            && f.get("policy") == Some(&"linear_gaussian")
            && f.get("reset") == Some(&"grounded_each_sample"),
        "unexpected MicroDuck capture"
    );
    let submissions = match number(&f, "reuse_warp_physics_graphs")? {
        0 => 25,
        1 => 60,
        _ => anyhow::bail!("invalid graph configuration"),
    };
    Ok(Capture {
        submissions,
        gradient: GradientWidths::recorded(
            f.get("gradient_threads_all").copied(),
            f.get("gradient_threads_none").copied(),
        )?,
    })
}

fn microduck(log: &str, worlds: u64, matched: bool, seed: u32) -> Result<Group> {
    let device = log
        .lines()
        .find(|l| l.starts_with("microduck_capture_v1\t"))
        .and_then(|l| l.split('\t').find_map(|f| f.strip_prefix("gpu=")))
        .map(str::to_owned);
    let mut group = Group {
        device,
        ..Group::default()
    };
    let capture = matched
        .then(|| microduck_capture(log, worlds, seed))
        .transpose()?;
    group.gradient = capture.map(|c| c.gradient);
    for line in log
        .lines()
        .filter(|l| l.starts_with("microduck_sample_v1\t"))
    {
        let f = record(line)?;
        ensure!(
            number(&f, "worlds")? == worlds
                && number(&f, "decisions")? == 6
                && number(&f, "ticks_per_decision")? == 4
                && number(&f, "ppo_epochs")? == 5
                && f.get("scope") == Some(&"submit_to_sync"),
            "unexpected MicroDuck workload"
        );
        let mode = f.get("mode").copied();
        let (target, check) = match (f.get("engine").copied(), mode) {
            (Some("rumoca"), Some("ordered")) => {
                (&mut group.ordered, "bitwise_final_state_and_ppo")
            }
            (Some("rumoca"), Some("atomic_gradient_norm")) => {
                (&mut group.native, "trajectory_and_ppo_sanity")
            }
            (Some("mujoco_warp"), Some("ALL")) => (&mut group.warp_all, "bitwise_replay"),
            (Some("mujoco_warp"), Some("NONE")) => (&mut group.warp, "finite_uninterrupted"),
            _ => anyhow::bail!("unexpected MicroDuck engine or reduction mode"),
        };
        if let Some(expected) = capture {
            let width = match mode {
                Some("ordered" | "ALL") => expected.gradient.deterministic,
                _ => expected.gradient.nondeterministic,
            };
            ensure!(
                number(&f, "submissions")? == expected.submissions
                    && number(&f, "gradient_threads")? == u64::from(width)
                    && f.get("check") == Some(&check),
                "mismatched MicroDuck submissions, gradient threads or verification"
            );
        }
        append(
            target,
            number(&f, "sample")?,
            number(&f, "elapsed_ns")? as f64 * 1e-9,
        )?;
    }
    Ok(group)
}

pub(super) fn median(times: &[f64]) -> f64 {
    let mut sorted = times.to_vec();
    sorted.sort_by(f64::total_cmp);
    (sorted[(sorted.len() - 1) / 2] + sorted[sorted.len() / 2]) * 0.5
}

impl Group {
    fn ratio(&self) -> f64 {
        median(&self.warp) / median(&self.native)
    }

    fn measurements(&self, task: &str) -> Vec<(&'static str, &[f64])> {
        let mut arms = vec![
            ("rumoca_deterministic", self.ordered.as_slice()),
            ("rumoca_nondeterministic", self.native.as_slice()),
            ("warp_default", self.warp.as_slice()),
        ];
        if task == "microduck" {
            arms.push(("warp_deterministic", self.warp_all.as_slice()));
        }
        arms
    }
}

fn load_block(args: &Args, log: &str, mjlab: Option<&Path>, task: &str) -> Result<Group> {
    let worlds = u64::from(args.worlds);
    let group = if let Some(path) = mjlab {
        agibot(
            log,
            &fs::read_to_string(path)?,
            worlds,
            args.matched,
            args.seed,
        )?
    } else {
        microduck(log, worlds, args.matched, args.seed.unwrap_or(17))?
    };
    for (label, times) in group.measurements(task) {
        ensure!(
            times.len() == args.samples as usize,
            "{label}: expected {} samples, got {}",
            args.samples,
            times.len()
        );
    }
    Ok(group)
}

fn report(group: &Group, task: &str, worlds: u64, prefix: &str) {
    let transitions = worlds * if task == "agibot" { 48 } else { 6 };
    for (label, times) in group.measurements(task) {
        let seconds = median(times);
        let min = times.iter().copied().fold(f64::INFINITY, f64::min);
        let max = times.iter().copied().fold(0., f64::max);
        let raw = times
            .iter()
            .map(|s| format!("{s:.9}"))
            .collect::<Vec<_>>()
            .join(",");
        println!(
            "{prefix}{task}\t{worlds}\t{label}\t{transitions}\t{seconds:.9}\t{min:.9}\t{max:.9}\t{:.2}\t{raw}",
            transitions as f64 / seconds
        );
    }
    eprintln!(
        "{prefix}{task}, {worlds} worlds, Rumoca nondeterministic / default Warp throughput {:.4}x (timing only)",
        group.ratio()
    );
}

fn duck_fingerprint(log: &str, expected: &str) -> Result<BTreeMap<String, String>> {
    let mut order = log
        .lines()
        .filter(|l| l.starts_with("microduck_sample_v1\t"))
        .map(|line| {
            record(line)?
                .get("engine")
                .copied()
                .context("missing engine")
        })
        .collect::<Result<Vec<_>>>()?;
    order.dedup();
    let next = if expected == "rumoca" {
        "mujoco_warp"
    } else {
        "rumoca"
    };
    ensure!(
        order == [expected, next],
        "wrong MicroDuck acquisition order"
    );
    let mut result = BTreeMap::new();
    for line in log
        .lines()
        .filter(|line| line.starts_with("microduck_input_v1\t"))
    {
        let f = record(line)?;
        let name = *f.get("name").context("missing input filename")?;
        let digest = *f.get("sha256").context("missing SHA-256")?;
        ensure!(
            digest.len() == 64
                && digest.bytes().all(|b| b.is_ascii_hexdigit())
                && result.insert(name.to_owned(), digest.to_owned()).is_none(),
            "invalid or duplicate input {name}"
        );
    }
    for name in [
        "walking-servo.cubin",
        "microduck_policy.cubin",
        "policy_actor.cubin",
        "policy_update.cubin",
        "policy_weights.bin",
        "policy_noise.bin",
        "qpos.bin",
        "qvel.bin",
        "qacc_warmstart.bin",
        "bam_history_start.bin",
    ] {
        ensure!(result.contains_key(name), "missing input hash for {name}");
    }
    ensure!(result.len() >= 11, "incomplete MicroDuck input manifest");
    Ok(result)
}

struct Blocks {
    task: &'static str,
    first: Group,
    second: Option<Group>,
    inputs: BTreeMap<String, String>,
    submissions: Option<u64>,
}

fn blocks(args: &Args) -> Result<Blocks> {
    let log = fs::read_to_string(&args.log)?;
    let worlds = u64::from(args.worlds);
    let task = if args.mjlab.is_some() {
        "agibot"
    } else {
        "microduck"
    };
    let group = load_block(args, &log, args.mjlab.as_deref(), task)?;
    let mut matched = Blocks {
        task,
        first: group,
        second: None,
        inputs: BTreeMap::new(),
        submissions: None,
    };
    let group = &matched.first;
    if let Some(path) = &args.reverse_log {
        let other = fs::read_to_string(path)?;
        ensure!(
            args.mjlab.is_some() == args.reverse_mjlab.is_some(),
            "both AgiBot blocks need an MJLab log"
        );
        let reversed = load_block(args, &other, args.reverse_mjlab.as_deref(), task)?;
        ensure!(
            group.device == reversed.device,
            "different devices between blocks"
        );
        if group.order.is_some() || reversed.order.is_some() {
            ensure!(
                group.order == Some(inputs::Order::Warp)
                    && reversed.order == Some(inputs::Order::Rumoca),
                "wrong AgiBot acquisition order"
            );
        }
        ensure!(
            group.policy == reversed.policy,
            "different initial policy between blocks"
        );
        ensure!(
            group.deployment == reversed.deployment,
            "different task or native build between blocks"
        );
        matched.inputs.clone_from(&group.deployment);
        ensure!(
            group.native != reversed.native && group.warp != reversed.warp,
            "repeated timing block"
        );
        if task == "microduck" {
            let seed = args.seed.unwrap_or(17);
            let manifest = duck_fingerprint(&log, "mujoco_warp")?;
            let capture = microduck_capture(&log, worlds, seed)?;
            ensure!(
                manifest == duck_fingerprint(&other, "rumoca")?
                    && capture == microduck_capture(&other, worlds, seed)?,
                "different MicroDuck inputs or launch groups between blocks"
            );
            matched.inputs = manifest;
            matched.submissions = Some(capture.submissions);
        }
        matched.second = Some(reversed);
    }
    Ok(matched)
}

pub(crate) fn run(args: &Args) -> Result<()> {
    let Blocks {
        task,
        first: group,
        second,
        ..
    } = blocks(args)?;
    let worlds = u64::from(args.worlds);
    let header = "task\tworlds\tengine_mode\ttransitions\tmedian_s\tmin_s\tmax_s\tsteps_per_s\telapsed_s_in_acquisition_order";
    if let Some(reversed) = second {
        println!("first_engine\t{header}");
        report(&group, task, worlds, "warp\t");
        report(&reversed, task, worlds, "rumoca\t");
        let mean = ((group.ratio().ln() + reversed.ratio().ln()) * 0.5).exp();
        eprintln!(
            "{task}, {worlds} worlds, geometric mean of two block ratios {mean:.4}x (descriptive only)"
        );
    } else {
        println!("{header}");
        report(&group, task, worlds, "");
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn retains_raw_order_and_rejects_missing_samples() {
        let mut times = vec![5., 1., 3., 2.];
        assert_eq!(median(&times), 2.5);
        assert!(append(&mut times, 6, 1.).is_err());
        assert!(append(&mut times, 4, 1.).is_err());
        assert!(append(&mut times, 5, f64::INFINITY).is_err());
        append(&mut times, 5, 4.).unwrap();
        assert_eq!(median(&times), 3.);
        assert_eq!(times, [5., 1., 3., 2., 4.]);
    }

    #[test]
    fn requires_both_learner_updates_and_final_physics_check() {
        let sample = serde_json::json!({
            "transitions": 48,
            "worlds_at_iteration_limit_on_last_step": 1,
            "rollout_and_update_seconds": [[0.4, 0.1], [0.3, 0.2]],
            "training_wall_seconds": 1.0,
            "weight_change": {"actor": 0.03, "critic": 0.02}
        });
        assert_eq!(checked_update(&sample, 1).unwrap(), 1.);
        assert!(checked_update(&sample, 2).is_err());
        for key in [
            "worlds_at_iteration_limit_on_last_step",
            "phase_device_interval_ms",
        ] {
            let mut invalid = sample.clone();
            invalid[key] = Value::Null;
            assert!(checked_update(&invalid, 1).is_err());
        }
        let mut invalid = sample.clone();
        invalid["rollout_and_update_seconds"][1] = serde_json::json!([0.3]);
        assert!(checked_update(&invalid, 1).is_err());
        let mut invalid = sample;
        invalid["weight_change"]["critic"] = 0.into();
        assert!(checked_update(&invalid, 1).is_err());
    }

    #[test]
    fn rejects_mixed_batches_and_incomplete_ppo() {
        let line = "microduck_sample_v1\tengine=rumoca mode=ordered worlds=8 decisions=6 ticks_per_decision=4 ppo_epochs=5 scope=submit_to_sync sample=1 elapsed_ns=1000000000";
        assert_eq!(microduck(line, 8, false, 17).unwrap().ordered, [1.]);
        assert!(microduck(line, 1, false, 17).is_err());
        assert!(microduck(&line.replace("epochs=5", "epochs=1"), 8, false, 17).is_err());
        assert!(
            agibot(
                "",
                r#"{"worlds":8,"measurement":"rollout"}"#,
                8,
                false,
                None
            )
            .is_err()
        );
    }

    #[test]
    fn paired_reduction_requires_two_intact_arms_and_initial_state_hashes() {
        let mut log = String::from(
            "microduck_sample_v1\tengine=mujoco_warp\nmicroduck_sample_v1\tengine=rumoca\n",
        );
        for name in [
            "model_5.pt",
            "walking-servo.cubin",
            "microduck_policy.cubin",
            "policy_actor.cubin",
            "policy_update.cubin",
            "policy_weights.bin",
            "policy_noise.bin",
            "qpos.bin",
            "qvel.bin",
            "qacc_warmstart.bin",
            "bam_history_start.bin",
        ] {
            log.push_str(&format!(
                "microduck_input_v1\tname={name}\tsha256={:064x}\n",
                17
            ));
        }
        let before = duck_fingerprint(&log, "mujoco_warp").unwrap();
        assert!(duck_fingerprint(&log, "rumoca").is_err());
        let wrong = log.replace("bam_history_start.bin", "bam_history_end.bin");
        assert!(duck_fingerprint(&wrong, "mujoco_warp").is_err());
        let other = log.replacen("11\n", "10\n", 1);
        assert_ne!(before, duck_fingerprint(&other, "mujoco_warp").unwrap());
        log.push_str("microduck_sample_v1\tengine=mujoco_warp\n");
        assert!(duck_fingerprint(&log, "mujoco_warp").is_err());
    }

    #[test]
    fn checks_acquisition_settings_on_every_sample() {
        let log = "microduck_capture_v1\tseed=17\tworlds=8\tmujoco=4.1.0\tmujoco-warp=4.1.0\twarp-lang=1.20.1\tgpu=NVIDIA GeForce RTX 3090\tpolicy=linear_gaussian\tfeatures=32\tmotors=15\theads=29\tupdates=1\treset=grounded_each_sample\tforward_refreshes=5\treuse_warp_physics_graphs=1\n\
            microduck_sample_v1\tengine=rumoca mode=ordered worlds=8 decisions=6 ticks_per_decision=4 ppo_epochs=5 scope=submit_to_sync sample=1 elapsed_ns=1000000000 submissions=60 gradient_threads=128 check=bitwise_final_state_and_ppo\n\
            microduck_order_v1\tfirst=rumoca\tverified_files=133";
        assert!(
            microduck(
                log.lines().take(2).collect::<Vec<_>>().join("\n").as_str(),
                8,
                true,
                17
            )
            .is_err()
        );
        assert_eq!(microduck(log, 8, true, 17).unwrap().ordered, [1.]);
        let schedule = log
            .replace(
                "seed=17",
                "seed=17\tgradient_threads_all=32\tgradient_threads_none=64",
            )
            .replace("gradient_threads=128", "gradient_threads=32");
        let arm = "microduck_sample_v1\tengine=mujoco_warp mode=NONE worlds=8 decisions=6 ticks_per_decision=4 ppo_epochs=5 scope=submit_to_sync sample=1 elapsed_ns=1000000000 submissions=60 gradient_threads=64 check=finite_uninterrupted";
        let tuned = format!("{schedule}\n{arm}");
        assert!(microduck(&tuned, 8, true, 17).is_ok());
        for mismatch in [
            tuned.replace("gradient_threads=64", "gradient_threads=32"),
            tuned.replace("gradient_threads=32", "gradient_threads=128"),
        ] {
            assert!(microduck(&mismatch, 8, true, 17).is_err());
        }
        assert!(microduck(log, 8, true, 18).is_err());
        assert!(microduck(&log.replace("seed=17", "seed=18"), 8, true, 18).is_ok());
        for (before, after) in [
            ("60", "25"),
            ("128", "64"),
            ("seed=17", "seed=18"),
            ("bitwise_final_state_and_ppo", "finite_uninterrupted"),
        ] {
            assert!(microduck(&log.replace(before, after), 8, true, 17).is_err());
        }
        assert!(microduck(&format!("{log}\n{log}"), 8, true, 17).is_err());
    }
}
