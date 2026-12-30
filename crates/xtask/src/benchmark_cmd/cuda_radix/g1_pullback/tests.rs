// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::Args;
use clap::Parser;

#[derive(Parser)]
struct Cli {
    #[command(flatten)]
    run: Args,
}

fn parse(flags: &str) -> Result<Args, clap::Error> {
    let base = "test out --compiler rumoca --msl Modelica".split_whitespace();
    Cli::try_parse_from(base.chain(flags.split_whitespace())).map(|cli| cli.run)
}

#[test]
fn training_module_is_an_explicit_build_choice() {
    assert!(!parse("--compile-only --objective").unwrap().window_only);
    assert!(
        parse("--compile-only --objective --window-only")
            .unwrap()
            .window_only
    );
    assert!(parse("--compile-only --step --window-only").is_err());
    assert!(parse("--objective --replay --window-only").is_err());
    assert!(parse("--objective --window-only").is_err());
}

#[test]
fn replay_plan_requires_live_training_and_owns_both_tapes() {
    let flags = "--objective --replay --interval-cubin step --window-reference seed
        --policy-modules fit targets cublas --update --execution-plan pick.toml";
    assert!(parse(flags).is_err());
    let live = format!("{flags} --train-output out --sampler sampler --train-updates 10");
    assert!(parse(&live).unwrap().execution_plan.is_some());
    assert!(!parse(&live).unwrap().full_replay);
    assert!(parse(&format!("{live} --full-replay")).unwrap().full_replay);
    assert!(parse("--objective --replay --full-replay").is_err());
    assert!(parse(&format!("{live} --checkpoint-mib 100")).is_err());
    assert!(parse(&format!("{live} --checkpoint-span 4")).is_err());
}

#[test]
fn joined_launch_limit_is_a_calibration_setting() {
    let flags = "--objective --replay --interval-cubin step --window-reference seed
        --policy-modules fit targets cublas --update --checkpoint-mib 100";
    let joined = format!("{flags} --checkpoint-span 4 --checkpoint-blocks-per-sm");
    assert_eq!(
        parse(&format!("{joined} 7"))
            .unwrap()
            .checkpoint_blocks_per_sm,
        Some(7)
    );
    assert!(parse(&format!("{joined} 0")).is_err());
    assert!(parse(&format!("{joined} 33")).is_err());
    assert!(parse(&format!("{flags} --checkpoint-blocks-per-sm 7")).is_err());
    assert!(parse(&format!("{joined} 7 --checkpoint-profile runs")).is_err());
}

#[test]
fn interpolating_requires_a_profile_and_cannot_change_calibration() {
    let flags = "--objective --replay --interval-cubin step --window-reference seed
        --policy-modules fit targets cublas --update --checkpoint-mib 100";
    let select = format!("{flags} --checkpoint-profile runs");
    assert!(!parse(&select).unwrap().interpolate_slopes);
    assert!(
        parse(&format!("{select} --interpolate-slopes"))
            .unwrap()
            .interpolate_slopes
    );
    assert!(parse(&format!("{flags} --interpolate-slopes")).is_err());
    assert!(parse(&format!("{flags} --slope-mib 20 --interpolate-slopes")).is_err());
    assert!(parse(&format!("{flags} --checkpoint-span 1 --interpolate-slopes")).is_err());
    assert!(parse(&format!("{select} --interpolate-slopes --slope-mib 20")).is_err());
}

#[test]
fn timing_requires_the_checked_interval() {
    assert!(parse("--time-interval --step --reference data --replay").is_ok());
    assert!(parse("--time-interval --step").is_err());
    assert!(parse("--time-interval --objective --reference data").is_err());
    assert!(parse("--time-interval --step --reference data --compile-only").is_err());
}
