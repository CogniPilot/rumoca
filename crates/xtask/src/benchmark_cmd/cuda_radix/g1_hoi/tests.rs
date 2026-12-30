// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{Train, configure_execution};
use clap::Parser;
use std::process::Command;

#[derive(Parser)]
struct Cli {
    #[command(flatten)]
    run: Train,
}

fn parse(flags: &str) -> Result<Train, clap::Error> {
    let base = "test out --task task --physics physics --fit fit --targets targets --cublas blas";
    Cli::try_parse_from(base.split_whitespace().chain(flags.split_whitespace()))
        .map(|args| args.run)
}

#[test]
fn apply_one_source_of_launch_settings() {
    let plan = "--execution-plan chosen.toml";
    assert!(parse(plan).is_ok());
    assert!(parse("--execution-plan chosen.toml --mapped-replay").is_ok());
    for conflict in [
        "--worlds 512",
        "--cache-products",
        "--checked-input-slice",
        "--serial-sampling",
        "--checkpoint-span 1",
        "--task-worlds-per-block 16",
        "--initial-policy warm",
        "--record-execution --probe-updates 5",
    ] {
        assert!(parse(&format!("{plan} {conflict}")).is_err(), "{conflict}");
    }
}

#[test]
fn short_or_partial_collector_pairs_cannot_calibrate() {
    assert!(parse("--record-execution").is_err());
    for invalid in [
        "--probe-updates 2",
        "--probe-updates 4",
        "--probe-updates 5 --preview-worlds 1",
    ] {
        let args = parse(&format!("--record-execution {invalid}")).unwrap();
        assert!(configure_execution(&args, &mut Command::new("cargo")).is_err());
    }
}

#[test]
fn launch_controls_do_not_require_a_new_module() {
    let args = parse("--serial-sampling --task-worlds-per-block 16 --checkpoint-span 2 --checkpoint-blocks-per-sm 5")
        .unwrap();
    let mut cmd = Command::new("cargo");
    configure_execution(&args, &mut cmd).unwrap();
    assert_eq!(
        cmd.get_args().collect::<Vec<_>>(),
        [
            "--task-worlds-per-block",
            "16",
            "--serial-sampling",
            "--checkpoint-span",
            "2",
            "--checkpoint-blocks-per-sm",
            "5"
        ]
    );
    assert!(parse("--task-worlds-per-block 0").is_err());
    assert!(parse("--task-worlds-per-block 33").is_err());
    assert!(parse("--checkpoint-blocks-per-sm 6").is_err());
}

#[test]
fn product_scheduling_requires_an_explicit_request() {
    for flag in [
        "--cache-products",
        "--checked-input-slice",
        "--mapped-replay",
    ] {
        for flags in ["", flag] {
            let mut cmd = Command::new("cargo");
            configure_execution(&parse(flags).unwrap(), &mut cmd).unwrap();
            assert_eq!(cmd.get_args().any(|arg| arg == flag), !flags.is_empty());
        }
        assert!(
            parse(&format!(
                "--preview-worlds 1 --preview-checkpoint saved {flag}"
            ))
            .is_err()
        );
    }
}

#[test]
fn both_actor_stacks_follow_the_explicit_experiment_widths() {
    for (flags, expected, reference) in [
        ("", "2048,1024,512,256", true),
        (
            "--actor-hidden 2048,1024,512,256",
            "2048,1024,512,256",
            true,
        ),
        ("--actor-hidden 512,256,128", "512,256,128", false),
    ] {
        let run = parse(flags).unwrap();
        assert_eq!(run.actor.is_reference(), reference);
        let mut cmd = Command::new("cargo");
        configure_execution(&run, &mut cmd).unwrap();
        let mut args = cmd
            .get_args()
            .skip_while(|&a| a != "--actor-hidden")
            .skip(1);
        assert_eq!(run.actor.csv(), expected);
        assert_eq!(args.next(), (!reference).then_some(expected.as_ref()));
    }
    for widths in ["512,,128", "0", "64,0", "-1", "a"] {
        assert!(parse(&format!("--actor-hidden {widths}")).is_err());
    }
}

#[test]
fn recomputation_requires_product_storage_and_a_single_source_of_launch_settings() {
    assert!(parse("--recompute-mask 33").is_err());
    assert!(parse("--execution-plan p --cache-products --recompute-mask 33").is_err());
    let run = parse("--cache-products --recompute-mask 33").unwrap();
    let mut cmd = Command::new("cargo");
    configure_execution(&run, &mut cmd).unwrap();
    let words: Vec<_> = cmd.get_args().collect();
    assert!(words.windows(2).any(|w| w == ["--recompute-mask", "33"]));
}

#[test]
fn interactive_runs_can_apply_the_study_launch() {
    let args = parse("--study-schedule --preview-worlds 128 --probe-updates 7").unwrap();
    let mut cmd = Command::new("cargo");
    configure_execution(&args, &mut cmd).unwrap();
    assert_eq!(
        cmd.get_args().collect::<Vec<_>>(),
        [
            "--task-worlds-per-block",
            "32",
            "--checkpoint-span",
            "0",
            "--cache-products",
            "--checked-input-slice"
        ]
    );
    for conflict in [
        "--checkpoint-span 1",
        "--execution-plan plan.toml",
        "--cache-products",
        "--serial-sampling",
    ] {
        assert!(parse(&format!("--study-schedule {conflict}")).is_err());
    }
}
