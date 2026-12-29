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
    for flag in ["--cache-products", "--checked-input-slice"] {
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
