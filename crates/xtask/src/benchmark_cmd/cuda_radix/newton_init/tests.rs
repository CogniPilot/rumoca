use super::{NewtonInitArgs, append_replay_options, rollout_batch};
use clap::{Parser, error::ErrorKind};
use std::{fs, path::PathBuf, process::Command};

#[derive(Debug, Parser)]
struct Cli {
    #[command(flatten)]
    options: NewtonInitArgs,
}

#[test]
fn newton_target_stages_shared_line_search_with_fixture_launch_abi() -> anyhow::Result<()> {
    use super::super::{CallPrecision, NEWTON_TEMPLATES, prepare_resident_target};
    use std::{fs, path::Path};

    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let shared = root.join(NEWTON_TEMPLATES);
    let fixture = root.join("examples/benchmarks/agibot_speed");
    let build = tempfile::tempdir()?;
    let target = build.path().join("target");
    prepare_resident_target(
        &root,
        &fixture,
        &target,
        CallPrecision::Binary32Wide,
        "newton_line_owners.cuh",
        &["newton_line_resident.cu", "warp_launch_abi.cuh"],
    )?;
    for (source, template) in [
        (&shared, "newton_line_resident.cu.jinja"),
        (&fixture, "warp_launch_abi.cuh.jinja"),
    ] {
        assert_eq!(
            fs::read(source.join(template))?,
            fs::read(target.join(template))?
        );
    }
    let owners = "newton_line_owners.cuh.jinja";
    let expected = [
        fs::read_to_string(shared.join("resident_operators.cuh.jinja"))?,
        fs::read_to_string(shared.join(owners))?,
        fs::read_to_string(shared.join("resident_owner_bindings.cuh.jinja"))?,
    ];
    assert_eq!(
        fs::read_to_string(target.join(owners))?,
        expected.join("\n")
    );
    Ok(())
}

const ROLLOUT: &[&str] = &[
    "newton",
    "rumoca",
    "msl",
    "out",
    "--cccl-include",
    "cccl",
    "--cudart-dir",
    "runtime",
    "--check",
    "--trace",
    "capture.npz",
    "--gradient",
    "--search",
    "--resident-hessian",
    "--radix",
    "radix",
    "--binned",
    "binned",
    "--euler-build",
    "prefix",
    "--euler-inertia",
    "inertia.cubin",
    "--live-actuation",
    "--live-dynamics",
    "--live-contact-rows",
    "--live-contact-jacobian",
    "--live-contact-allocation",
    "--live-collision-geometry",
    "--live-contact-publication",
    "--live-constraint-prefix",
    "--standalone-rollout",
];

#[test]
fn cooperative_rollouts_skip_the_clock_build_and_legacy_layout() -> anyhow::Result<()> {
    use super::SearchBuild;

    let scratch = tempfile::tempdir()?;
    let path = scratch.path();
    let mut options = Cli::try_parse_from(ROLLOUT)?.options;
    options.replay_search_build = Some(path.join("absent-clock"));
    let mut run = Command::new("runner");
    SearchBuild::prepare(path, &options, path)?.append(&mut run);
    assert!(run.get_args().eq(["--cooperative-search"]));

    options.standalone_rollout = false;
    assert!(SearchBuild::prepare(path, &options, path).is_err());
    options.reference_cooperative_search = vec!["initial".into(), "stable".into()];
    assert!(matches!(
        SearchBuild::prepare(path, &options, path)?,
        SearchBuild::Cooperative
    ));
    Ok(())
}

#[test]
fn direct_scatter_requires_generated_owners_and_does_not_leak_into_replays() -> anyhow::Result<()> {
    let target = tempfile::tempdir()?;
    let marker = target.path().join("direct_scatter");
    let fused = target.path().join("fused_scatter");
    let mut command = ROLLOUT.to_vec();
    command.push("--fused-scatter");
    assert_eq!(
        Cli::try_parse_from(&command).unwrap_err().kind(),
        ErrorKind::MissingRequiredArgument
    );
    command.push("--direct-scatter");
    assert_eq!(
        Cli::try_parse_from(&command).unwrap_err().kind(),
        ErrorKind::MissingRequiredArgument
    );
    command.push("--warp-gradient");
    let direct = Cli::try_parse_from(&command)?.options;
    super::stage_scatter_flags(target.path(), &direct)?;
    assert!(marker.is_file() && fused.is_file());
    let baseline = Cli::try_parse_from(ROLLOUT)?.options;
    super::stage_scatter_flags(target.path(), &baseline)?;
    assert!(!marker.exists() && !fused.exists());
    Ok(())
}

#[test]
fn panel_cache_requires_standalone_rollout_and_can_override_stage_replay() -> anyhow::Result<()> {
    let mut cli = ROLLOUT.to_vec();
    assert!(!Cli::try_parse_from(&cli)?.options.cache_search_panels);
    cli.pop();
    cli.push("--cache-search-panels");
    assert_eq!(
        Cli::try_parse_from(&cli).unwrap_err().kind(),
        ErrorKind::MissingRequiredArgument
    );
    cli.extend(["--standalone-rollout", "--replay-stages", "previous"]);
    let args = Cli::try_parse_from(cli)?.options;
    assert!(args.cache_search_panels);
    assert_eq!(args.replay_stages, Some("previous".into()));
    Ok(())
}

#[test]
fn optimized_schedules_require_their_own_build_inputs() -> anyhow::Result<()> {
    let mut cli = ROLLOUT.to_vec();
    cli.extend(["--warp-contact-pack", "--packed-mass-gather"]);
    let args = Cli::try_parse_from(&cli)?.options;
    assert!(args.warp_contact_pack && args.packed_mass_gather);
    cli.extend(["--replay-cubin", "original.cubin"]);
    assert_eq!(
        Cli::try_parse_from(cli).unwrap_err().kind(),
        ErrorKind::ArgumentConflict
    );
    let mut check = ROLLOUT[..11].to_vec();
    check.extend(["--live-convex-gjk", "--convex-local-bytes", "256"]);
    assert_eq!(
        Cli::try_parse_from(&check)?.options.convex_local_bytes,
        Some(256)
    );
    check.extend(["--replay-cubin", "archived.cubin"]);
    assert_eq!(
        Cli::try_parse_from(check).unwrap_err().kind(),
        ErrorKind::ArgumentConflict
    );
    Ok(())
}

#[test]
fn warp_gradient_is_opt_in_and_allows_reuse_of_other_stages() {
    let args = Cli::try_parse_from(ROLLOUT).unwrap().options;
    assert!(!args.warp_gradient);
    let mut standalone = ROLLOUT.to_vec();
    standalone.extend(["--warp-gradient", "--replay-stages", "previous"]);
    let args = Cli::try_parse_from(standalone).unwrap().options;
    assert!(args.warp_gradient && args.standalone_rollout);
    assert_eq!(args.replay_stages, Some("previous".into()));

    let mut missing = ROLLOUT.to_vec();
    missing.truncate(missing.iter().position(|arg| *arg == "--check").unwrap());
    missing.push("--warp-gradient");
    assert_eq!(
        Cli::try_parse_from(missing).unwrap_err().kind(),
        ErrorKind::MissingRequiredArgument
    );
}

#[test]
fn warp_gradient_stages_the_cuda_binned_owners_and_bridges() -> anyhow::Result<()> {
    use super::super::{binned::stage_gradient_headers, scatter_fixtures};
    use std::{fs, path::Path};

    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let build = tempfile::tempdir()?;
    let binned = build.path().join("binned");
    let generated = build.path().join("warp-gradient/generated");
    fs::create_dir_all(binned.join("generated"))?;
    let owners = [
        "binned_encoding.cuh",
        "binned_reduce.cuh",
        "binned_round.cuh",
        "binned_apply.cuh",
    ];
    for name in owners {
        fs::write(binned.join("generated").join(name), name)?;
    }
    stage_gradient_headers(&root, &binned, &generated)?;
    for name in owners {
        assert_eq!(fs::read_to_string(generated.join(name))?, name);
    }
    for bridge in ["binned_reduce_operators.cuh", "binned_apply_warp.cu"] {
        assert_eq!(
            fs::read(generated.join(bridge))?,
            fs::read(scatter_fixtures(&root).join(bridge))?
        );
    }
    Ok(())
}

#[test]
fn paired_timing_generates_its_own_reference_and_requires_samples() {
    let mut cli = ROLLOUT.to_vec();
    let extra = [
        "--compare-warp",
        "python",
        "model.xml",
        "--rollout-samples",
        "5",
    ];
    cli.extend(extra);
    assert_eq!(
        Cli::try_parse_from(&cli).unwrap_err().kind(),
        ErrorKind::ArgumentConflict
    );
    cli.retain(|x| !matches!(*x, "--trace" | "capture.npz"));
    let options = Cli::try_parse_from(&cli).unwrap().options;
    assert_eq!(options.training.rollout_samples, Some(5));
    assert_eq!(options.compare_warp.len(), 2);
    assert!(options.trace.is_empty());
    cli.truncate(cli.len() - 2);
    assert_eq!(
        Cli::try_parse_from(cli).unwrap_err().kind(),
        ErrorKind::MissingRequiredArgument
    );
}

#[test]
fn world_count_is_bounded_and_requires_timed_standalone_rollouts() {
    let parse = |extra: &[&str]| Cli::try_parse_from(ROLLOUT.iter().chain(extra));
    assert_eq!(parse(&[]).unwrap().options.training.rollout_worlds, 24);
    assert_eq!(
        parse(&["--rollout-worlds", "64"]).unwrap_err().kind(),
        ErrorKind::MissingRequiredArgument
    );
    let timed = |worlds: &str| parse(&["--rollout-samples", "2", "--rollout-worlds", worlds]);
    for worlds in [1, 4, 24, 4096, 8192] {
        let args = timed(&worlds.to_string()).unwrap().options;
        assert_eq!(args.training.rollout_worlds, worlds);
        assert_eq!(args.training.rollout_samples, Some(2));
    }
    assert!(timed("0").is_err());
    assert!(timed("8193").is_err());
}

#[test]
fn joint_policy_build_requires_mjlab_and_both_tool_paths() -> anyhow::Result<()> {
    let parse = |extra: &[&str]| Cli::try_parse_from(ROLLOUT.iter().chain(extra));
    let update = &["--mjlab-update", "build", "capture", "library"][..];
    let tools = &["--build-mjlab-policy", "nvcc12", "include"][..];
    assert!(parse(tools).is_err());
    assert!(parse(&[update, &tools[..2]].concat()).is_err());
    assert!(
        parse(update)?
            .options
            .training
            .build_mjlab_policy
            .is_empty()
    );
    let args = parse(&[update, tools].concat())?.options;
    assert_eq!(
        args.training.build_mjlab_policy,
        [PathBuf::from("nvcc12"), PathBuf::from("include")]
    );
    Ok(())
}

#[test]
fn mjlab_update_excludes_hosted_training_and_timing() -> anyhow::Result<()> {
    let parse = |extra: &[&str]| Cli::try_parse_from(ROLLOUT.iter().chain(extra));
    let policy = ["--policy-build", "signals"];
    let mjlab = ["--mjlab-update", "build", "capture", "library"];
    let base = [&policy[..], &mjlab].concat();
    assert!(parse(&mjlab)?.options.training.policy_build.is_none());
    assert!(parse(&["--mjlab-recorded-physics"]).is_err());
    assert!(parse(&[&policy[..], &mjlab[..3]].concat()).is_err());
    let args = parse(&[&base[..], &["--mjlab-recorded-physics"]].concat())?.options;
    assert!(args.training.mjlab_recorded_physics);
    assert_eq!(args.training.mjlab_update.len(), 3);
    for extra in [
        &["--ppo-epochs", "5"][..],
        &["--rollout-samples", "1"],
        &["--compare-atomic-scatter"],
        &["--estimate-time"],
        &["--calibrate-gradient"],
    ] {
        assert!(parse(&[&base[..], extra].concat()).is_err(), "{extra:?}");
    }
    let multiple = parse(&[&base[..], &["--training-updates", "2"]].concat())?.options;
    assert!(rollout_batch::validate(&multiple).is_err());
    let missing_trace = ROLLOUT
        .iter()
        .filter(|&&arg| !matches!(arg, "--trace" | "capture.npz"));
    assert!(Cli::try_parse_from(missing_trace.chain(&base)).is_err());
    Ok(())
}

#[test]
fn mjlab_timing_requires_native_updates_and_checked_fused_scatter() -> anyhow::Result<()> {
    let parse = |extra: &[&str]| Cli::try_parse_from(ROLLOUT.iter().chain(extra));
    let update = &["--mjlab-update", "build", "capture", "library"][..];
    let timing = &["--mjlab-samples", "7"][..];
    let atomic = &["--compare-nondeterministic"][..];
    let fused = &["--warp-gradient", "--direct-scatter", "--fused-scatter"][..];
    assert!(parse(timing).is_err());
    for count in ["0", "1", "1000", "1001"] {
        let flags = [update, &["--mjlab-samples", count]].concat();
        assert_eq!(parse(&flags).is_ok(), matches!(count, "1" | "1000"));
    }
    assert!(parse(&[update, timing, &["--mjlab-recorded-physics"]].concat()).is_err());
    assert!(parse(&[update, atomic, fused].concat()).is_err());
    assert!(parse(&[update, timing, atomic].concat()).is_err());
    let with_replay = [update, timing, atomic, fused, &["--replay-stages", "old"]].concat();
    let args = parse(&with_replay)?.options;
    assert!(args.compare_atomic_scatter);
    let legacy = [update, timing, &["--compare-atomic-scatter"], fused].concat();
    assert!(parse(&legacy)?.options.compare_atomic_scatter);
    assert_eq!(args.training.mjlab_samples, Some(7));
    let check = &["--mjlab-check-sampling", "witness"][..];
    assert!(parse(&[update, timing, check].concat()).is_err());
    assert!(parse(&[update, &["--mjlab-updates", "2"]].concat()).is_err());
    for count in ["0", "1", "41", "42"] {
        let flags = [update, timing, &["--mjlab-updates", count], check].concat();
        assert_eq!(parse(&flags).is_ok(), matches!(count, "1" | "41"));
    }
    rollout_batch::validate(&args)?;
    assert!(parse(&[&with_replay[..], &["--row-counter", "counter"]].concat()).is_err());
    Ok(())
}

#[test]
fn mjlab_live_worlds_require_timing_and_allow_a_sampling_check() {
    let base = &["--mjlab-update", "build", "capture", "library"][..];
    let timed = &["--mjlab-samples", "1"][..];
    let live = &["--mjlab-updates", "2"][..];
    let parse = |flags: &[&str]| Cli::try_parse_from(ROLLOUT.iter().chain(flags));
    let width = &["--mjlab-live-worlds", "8192"][..];
    let output = &["--mjlab-record-live", "recording"][..];
    let sampling = &["--mjlab-check-sampling", "witness"][..];
    assert!(parse(&[base, timed, live, width, output].concat()).is_err());
    assert!(parse(&[base, timed, live, sampling, output].concat()).is_err());
    assert!(parse(&[base, timed, live, width, sampling, output].concat()).is_ok());
    let physics = &["--mjlab-record-physics"][..];
    assert!(parse(&[base, timed, live, width, sampling, physics].concat()).is_err());
    assert!(parse(&[base, timed, live, width, sampling, output, physics].concat()).is_ok());
    assert!(parse(&[base, timed, width].concat()).is_err());
    assert!(parse(&[base, live, width].concat()).is_err());
    assert!(parse(&[timed, live, width].concat()).is_err());
    let check = &["--mjlab-check-sampling", "witness"][..];
    assert!(parse(&[base, timed, live, width, check].concat()).is_ok());
    for count in ["0", "1", "3", "4", "8192", "8193"] {
        let flags = [base, timed, live, &["--mjlab-live-worlds", count]].concat();
        assert_eq!(
            parse(&flags).is_ok(),
            matches!(count, "1" | "3" | "4" | "8192")
        );
    }
}

#[test]
fn mjlab_launch_profile_requires_two_pass_rows_and_a_live_witness() -> anyhow::Result<()> {
    let base = &[
        "--mjlab-update",
        "build",
        "capture",
        "library",
        "--mjlab-samples",
        "1",
        "--mjlab-updates",
        "1",
        "--mjlab-launch-profile",
        ".",
    ][..];
    let width = &["--mjlab-live-worlds", "1"][..];
    let witness = &["--mjlab-check-sampling", "."][..];
    let counter = &["--row-counter", "counter"][..];
    let parse = |flags: &[&str]| Cli::try_parse_from(ROLLOUT.iter().chain(flags));
    assert!(parse(&[base, width, witness].concat()).is_err());
    assert!(parse(&[base, width, counter].concat()).is_err());
    assert!(parse(&[base, witness, counter].concat()).is_err());
    let args = parse(&[base, width, witness, counter].concat())?.options;
    let mut command = Command::new("runner");
    append_replay_options(&mut command, &args, None)?;
    let flags = command.get_args().collect::<Vec<_>>();
    let path = PathBuf::from(".").canonicalize()?;
    assert!(
        flags
            .windows(2)
            .any(|pair| pair[0] == "--mjlab-launch-profile" && pair[1] == path.as_os_str())
    );
    Ok(())
}

#[test]
fn mjlab_replays_a_small_seed_at_the_live_width() -> anyhow::Result<()> {
    let temp = tempfile::tempdir()?;
    let root = temp.path();
    let library = root.join("libcublasLt.so");
    fs::write(&library, [])?;
    fs::write(root.join("worlds.bin"), 32_u32.to_le_bytes())?;
    let mut args = Cli::try_parse_from(ROLLOUT)?.options;
    args.training.mjlab_update = vec![root.into(), root.into(), library];
    args.training.mjlab_samples = Some(1);
    args.training.mjlab_updates = Some(2);
    args.training.mjlab_live_worlds = Some(8192);
    let args = rollout_batch::mjlab_args(&args)?;
    assert_eq!(args.training.rollout_worlds, 32);
    for option in [None, Some("--atomic-scatter")] {
        let mut command = Command::new("runner");
        append_replay_options(&mut command, &args, option)?;
        let flags: Vec<_> = command.get_args().collect();
        for flag in ["--worlds", "--mjlab-live-worlds"] {
            assert!(
                flags
                    .windows(2)
                    .any(|pair| pair[0] == flag && pair[1] == "8192")
            );
        }
    }
    Ok(())
}

#[test]
fn mjlab_uses_the_capture_width_and_flat_task_limits() -> anyhow::Result<()> {
    let temp = tempfile::tempdir()?;
    let root = temp.path();
    let library = root.join("libcublasLt.so");
    fs::write(&library, [])?;
    let mut args = Cli::try_parse_from(ROLLOUT)?.options;
    args.training.mjlab_update = vec![root.into(), root.into(), library];
    let count = root.join("worlds.bin");
    fs::write(&count, [4])?;
    assert!(rollout_batch::mjlab_args(&args).is_err());
    for worlds in [3_u32, 4, 8, 32, 33] {
        fs::write(&count, worlds.to_le_bytes())?;
        let resolved = rollout_batch::mjlab_args(&args);
        if (4..=32).contains(&worlds) {
            let resolved = resolved?;
            assert_eq!(
                (
                    resolved.training.rollout_worlds,
                    resolved.training.rollout_decisions
                ),
                (worlds, 24)
            );
        } else {
            assert!(resolved.is_err());
        }
    }
    assert_eq!(
        (
            args.training.rollout_worlds,
            args.training.rollout_decisions
        ),
        (24, 6)
    );
    fs::write(root.join("implicitfast.bin"), [0])?;
    assert!(rollout_batch::stage_mjlab_limits(root).is_err());
    fs::write(root.join("implicitfast.bin"), [1])?;
    rollout_batch::stage_mjlab_limits(root)?;
    assert_eq!(
        fs::read(root.join("iteration_limit.bin"))?,
        10_i64.to_le_bytes()
    );
    assert_eq!(
        fs::read(root.join("line_iteration_limit.bin"))?,
        20_i64.to_le_bytes()
    );
    Ok(())
}

#[test]
fn policy_horizon_requires_a_timed_policy_and_compiled_extent() {
    let parse = |extra: &[&str]| Cli::try_parse_from(ROLLOUT.iter().chain(extra));
    assert_eq!(parse(&[]).unwrap().options.training.rollout_decisions, 6);
    let horizon = ["--rollout-decisions", "24"];
    let timed = ["--rollout-samples", "3"];
    let policy = ["--policy-build", "model"];
    for missing in [timed, policy] {
        assert_eq!(
            parse(&[horizon, missing].concat()).unwrap_err().kind(),
            ErrorKind::MissingRequiredArgument
        );
    }
    for extent in ["0", "6", "12", "24", "96"] {
        let args = parse(&[["--rollout-decisions", extent], timed, policy].concat())
            .unwrap()
            .options;
        assert_eq!(
            super::rollout_batch::validate(&args).is_ok(),
            matches!(extent, "6" | "24")
        );
    }
}

#[test]
fn consecutive_updates_require_timed_deterministic_ppo() {
    let parse = |extra: &[&str]| Cli::try_parse_from(ROLLOUT.iter().chain(extra));
    assert_eq!(parse(&[]).unwrap().options.training.training_updates, 1);
    assert!(parse(&["--training-updates", "0"]).is_err());
    let timed = ["--rollout-samples", "3"];
    let policy = ["--policy-build", "model", "--ppo-epochs", "5"];
    let updates = ["--training-updates", "2"];
    let validate = |extra: &[&str]| {
        let flags = parse(&[&updates[..], extra].concat()).unwrap().options;
        super::rollout_batch::validate(&flags)
    };
    assert!(validate(&timed).is_err());
    assert!(validate(&policy).is_err());
    let mut options = parse(&[&timed[..], &policy, &updates].concat())
        .unwrap()
        .options;
    assert!(super::rollout_batch::validate(&options).is_ok());
    options.compare_warp_default = true;
    assert!(super::rollout_batch::validate(&options).is_err());
    options.compare_warp_default = false;
    options.training.ppo_epochs = Some(i32::MAX as u32 / 2);
    assert!(super::rollout_batch::validate(&options).is_ok());
    options.training.ppo_epochs = Some(i32::MAX as u32 / 2 + 1);
    assert!(super::rollout_batch::validate(&options).is_err());
    options.training.ppo_epochs = Some(u32::MAX);
    assert!(super::rollout_batch::validate(&options).is_err());
}

#[test]
fn compact_scatter_requires_three_positive_record_counts() {
    let parse = |values: &[&str]| {
        let mut args = ROLLOUT.to_vec();
        args.push("--scatter-capacity");
        args.extend_from_slice(values);
        Cli::try_parse_from(args)
    };
    assert!(parse(&["4096", "2048"]).is_err());
    assert!(parse(&["4096", "0", "448"]).is_err());
    let args = parse(&["4096", "2048", "448"]).unwrap().options;
    assert_eq!(args.scatter_capacity, [4096, 2048, 448]);
    assert!(
        Cli::try_parse_from(ROLLOUT)
            .unwrap()
            .options
            .scatter_capacity
            .is_empty()
    );
}

#[test]
fn fit_scatter_requires_timed_warp_gradient_with_initial_budgets() -> anyhow::Result<()> {
    let parse = |extra: &[&str]| Cli::try_parse_from(ROLLOUT.iter().chain(extra));
    let gradient = ["--warp-gradient"];
    let budgets = ["--scatter-capacity", "4096", "8192", "1024"];
    let samples = ["--rollout-samples", "3"];
    let required = [&gradient[..], &budgets, &samples];
    for missing in 0..required.len() {
        let mut flags = required.to_vec();
        flags.remove(missing);
        flags.push(&["--fit-scatter"]);
        assert_eq!(
            parse(&flags.concat()).unwrap_err().kind(),
            ErrorKind::MissingRequiredArgument
        );
    }

    let target = tempfile::tempdir()?;
    let marker = target.path().join("fit_scatter");
    let mut flags = required.concat();
    let baseline = parse(&flags)?.options;
    assert!(!baseline.fit_scatter);
    flags.extend(["--fit-scatter", "--replay-stages", "previous"]);
    let fitted = parse(&flags)?.options;
    assert!(fitted.fit_scatter);
    super::stage_scatter_flags(target.path(), &fitted)?;
    assert!(std::fs::read(&marker)?.is_empty());
    super::stage_scatter_flags(target.path(), &baseline)?;
    assert!(!marker.try_exists()?);
    assert!(target.path().join("warp_gradient").is_file());
    Ok(())
}

#[test]
fn standalone_rollout_requires_all_live_producers() {
    let args = Cli::try_parse_from(ROLLOUT).unwrap().options;
    assert!(args.standalone_rollout);
    assert!(!args.native_rollout && !args.full_solve && !args.second_search);
    let flags = ROLLOUT.iter().filter(|&arg| arg.starts_with("--live-"));
    for flag in flags.chain(
        [
            "--gradient",
            "--check",
            "--search",
            "--resident-hessian",
            "--standalone-rollout",
        ]
        .iter(),
    ) {
        let missing = ROLLOUT.iter().filter(|&arg| arg != flag);
        let error = Cli::try_parse_from(missing).unwrap_err();
        assert_eq!(error.kind(), ErrorKind::MissingRequiredArgument, "{flag}");
    }
}

#[test]
fn directed_box_probes_require_the_convex_verifier() {
    let mut cli = vec![
        "newton",
        "rumoca",
        "msl",
        "out",
        "--cccl-include",
        "cccl",
        "--cudart-dir",
        "runtime",
        "--check",
        "--compare-convex-boxes",
        "python",
        "model.xml",
    ];
    assert!(Cli::try_parse_from(&cli).is_err());
    cli.push("--live-convex-gjk");
    let options = Cli::try_parse_from(cli).unwrap().options;
    assert!(options.trace.is_empty() && options.compare_convex_boxes.len() == 2);
}

#[test]
fn standalone_rollout_accepts_native_convex_or_a_reused_cubin() {
    let build = ["--live-convex-contacts"];
    let reuse = ["--convex-cubin", "convex_gjk.cubin"];
    let args = Cli::try_parse_from(ROLLOUT.iter().chain(&build))
        .unwrap()
        .options;
    assert!(args.live_convex_contacts && args.convex_cubin.is_none());
    let args = Cli::try_parse_from(ROLLOUT.iter().chain(&reuse))
        .unwrap()
        .options;
    assert!(!args.live_convex_contacts && args.convex_cubin.is_some());
    let error = Cli::try_parse_from(ROLLOUT.iter().chain(&build).chain(&reuse)).unwrap_err();
    assert_eq!(error.kind(), ErrorKind::ArgumentConflict);
}

const SETUP: &[&str] = &[
    "--reference-setup",
    "dof.cubin",
    "solver.cubin",
    "grad.cubin",
];
const INITIAL_PRODUCTS: &[&str] = &[
    "--reference-initial-products",
    "inertia.cubin",
    "jaref.cubin",
    "initial_rows.cubin",
];

#[test]
fn initial_products_require_both_setup_and_row_update() -> anyhow::Result<()> {
    let mut audit = ROLLOUT
        .iter()
        .copied()
        .take_while(|&arg| arg != "--euler-build")
        .collect::<Vec<_>>();
    audit.extend_from_slice(INITIAL_PRODUCTS);
    audit.extend([
        "--reference-ray",
        "mass.cubin",
        "jacobian.cubin",
        "--reference-line-search",
        "line.cubin",
    ]);
    let rows = ["--reference-row-update", "rows.cubin"];
    for only in [SETUP, &rows] {
        let error = Cli::try_parse_from(audit.iter().chain(only)).unwrap_err();
        assert_eq!(error.kind(), ErrorKind::MissingRequiredArgument, "{only:?}");
    }
    let args = Cli::try_parse_from(audit.iter().chain(SETUP).chain(&rows))?.options;
    assert_eq!(args.audit.reference_initial_products.len(), 3);
    Ok(())
}

#[test]
fn standalone_rollout_excludes_reference_kernels() {
    for extra in [
        SETUP,
        INITIAL_PRODUCTS,
        &["--reference-ray", "mass.cubin", "jacobian.cubin"][..],
        &[
            "--reference-hessian-seed",
            "seed.cubin",
            "--reference-hessian-groups",
            "groups.cubin",
        ],
        &["--native-rollout"],
        &["--full-solve"],
        &["--live-convex-gjk"],
    ] {
        let error = Cli::try_parse_from(ROLLOUT.iter().chain(extra)).unwrap_err();
        assert_eq!(error.kind(), ErrorKind::ArgumentConflict, "{extra:?}");
    }
}

#[test]
fn row_counter_requires_a_row_kernel_and_a_counter_library() -> anyhow::Result<()> {
    let mut audit = ROLLOUT
        .iter()
        .copied()
        .take_while(|&arg| arg != "--euler-build")
        .collect::<Vec<_>>();
    let directory = tempfile::tempdir()?;
    audit.extend(["--row-counter", directory.path().to_str().unwrap()]);
    assert_eq!(
        Cli::try_parse_from(&audit).unwrap_err().kind(),
        ErrorKind::MissingRequiredArgument
    );
    audit.extend([
        "--reference-ray",
        "mass.cubin",
        "jacobian.cubin",
        "--reference-line-search",
        "line.cubin",
        "--reference-row-update",
        "ordered.cubin",
    ]);
    let options = Cli::try_parse_from(&audit)?.options;
    assert_eq!(options.audit.row_counter.as_deref(), Some(directory.path()));
    let error = super::run(directory.path(), &options).unwrap_err();
    assert!(error.to_string().contains("librumoca_counter.so"));
    Ok(())
}

#[test]
fn ordered_rows_allow_stage_replay_but_exclude_atomic_comparisons() -> anyhow::Result<()> {
    let mut cli = ROLLOUT.to_vec();
    assert!(
        Cli::try_parse_from(&cli)?
            .options
            .audit
            .row_counter
            .is_none()
    );
    cli.extend(["--row-counter", "counter", "--replay-stages", "previous"]);
    let args = Cli::try_parse_from(&cli)?.options;
    assert_eq!(args.audit.row_counter, Some("counter".into()));
    assert_eq!(args.replay_stages, Some("previous".into()));
    cli.extend([
        "--compare-atomic-scatter",
        "--warp-gradient",
        "--direct-scatter",
        "--fused-scatter",
        "--policy-build",
        "policy",
        "--ppo-epochs",
        "5",
        "--rollout-samples",
        "9",
    ]);
    assert_eq!(
        Cli::try_parse_from(cli).unwrap_err().kind(),
        ErrorKind::ArgumentConflict
    );
    Ok(())
}

#[test]
fn atomic_scatter_needs_a_separate_checked_ppo_timing() -> anyhow::Result<()> {
    let mut cli = ROLLOUT.to_vec();
    cli.push("--compare-atomic-scatter");
    assert!(Cli::try_parse_from(&cli).is_err());
    cli.extend([
        "--warp-gradient",
        "--direct-scatter",
        "--fused-scatter",
        "--policy-build",
        "policy",
        "--ppo-epochs",
        "5",
        "--rollout-samples",
        "9",
    ]);
    for missing in ["--ppo-epochs", "--rollout-samples"] {
        let mut incomplete = cli.clone();
        let offset = incomplete.iter().position(|&v| v == missing).unwrap();
        incomplete.drain(offset..offset + 2);
        assert!(Cli::try_parse_from(incomplete).is_err());
    }
    assert!(Cli::try_parse_from(&cli)?.options.compare_atomic_scatter);
    cli.extend(["--training-updates", "2"]);
    let flags = Cli::try_parse_from(cli)?.options;
    assert!(super::rollout_batch::validate(&flags).is_err());
    Ok(())
}

#[test]
fn unordered_warp_control_is_additional_to_paired_training() {
    let mut cli = ROLLOUT.to_vec();
    cli.retain(|x| !matches!(*x, "--trace" | "capture.npz"));
    cli.extend(["--rollout-samples", "5", "--compare-warp-default"]);
    assert!(Cli::try_parse_from(&cli).is_err());
    cli.extend([
        "--compare-warp",
        "python",
        "model.xml",
        "--policy-build",
        "policy",
    ]);
    assert!(Cli::try_parse_from(&cli).is_err());
    cli.extend(["--ppo-epochs", "5"]);
    let flags = Cli::try_parse_from(&cli).unwrap().options;
    assert!(flags.compare_warp_default && flags.training.ppo_epochs == Some(5));
    assert!(!flags.compare_warp_ordered);
    cli.push("--compare-warp-ordered");
    assert!(
        Cli::try_parse_from(&cli)
            .unwrap()
            .options
            .compare_warp_ordered
    );
    cli.retain(|&x| x != "--compare-warp-default");
    assert!(Cli::try_parse_from(cli).is_err());
}
