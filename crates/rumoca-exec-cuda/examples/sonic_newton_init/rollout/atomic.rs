// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Integrity checks for the additional timing run that permits unordered sums.

use super::{Field, Replay, Result, Source, WORD, ticks, world_count};
use crate::ROWS;

pub(super) fn audit(
    source: &Source<'_>,
    replay: &Replay<'_>,
    history: &[Field],
    warmup: bool,
) -> Result<()> {
    if replay.resets.len() != 1 {
        return Err("atomic comparison requires one training update".into());
    }
    replay
        .controller
        .as_ref()
        .ok_or("missing controller")?
        .check_atomic(source)?;
    replay
        .learner
        .as_ref()
        .ok_or("missing PPO")?
        .check_atomic_update(warmup, None)?;
    let limit = u32::try_from(i64::from_le_bytes(source.words("iteration_limit", 1)?[0]))?;
    let mut minimum_rows = vec![0_u32; world_count() * if warmup { ticks() } else { 1 }];
    for field in history {
        let n = world_count() * field.width;
        let (count, address) = if warmup {
            (ticks() * n, field.output)
        } else {
            (n, field.ptr)
        };
        let mut words = vec![[0; WORD]; count];
        source
            .device
            .copy_bytes_d2h(words.as_flattened_mut(), address)?;
        let expected = field.expected(source, true)?;
        let expected = &expected[expected.len() - count..];
        check(field.name, &words, expected, warmup, limit)?;
        // These three counts are recorded before nefc in Step::history.
        if matches!(field.name, "ne" | "nf" | "nl") {
            for (minimum, word) in minimum_rows.iter_mut().zip(words) {
                *minimum += u32::from_le_bytes(word);
            }
        } else if field.name == "nefc"
            && words
                .iter()
                .zip(&minimum_rows)
                .any(|(&word, &minimum)| minimum == 0 || u32::from_le_bytes(word) < minimum)
        {
            return Err("atomic rollout lost permanent or limit rows".into());
        }
    }
    Ok(())
}

fn check(
    name: &str,
    words: &[[u8; WORD]],
    expected: &[[u8; WORD]],
    warmup: bool,
    limit: u32,
) -> Result<()> {
    let mut changed = 0;
    let mut total = 0_u64;
    let mut peak = 0.0_f64;
    for (i, (&got, &want)) in words.iter().zip(expected).enumerate() {
        changed += usize::from(got != want);
        let value = u32::from_le_bytes(got);
        let valid = match name {
            field if field.starts_with("status_") || field == "euler_output_overflow" => value == 0,
            "euler_output_time" => got == want,
            "ne" | "nf" => got == want && value <= ROWS as u32,
            "solver_niter" => {
                total += u64::from(value);
                (1..=limit).contains(&value)
            }
            "contact_count" | "nefc" | "nl" => {
                total += u64::from(value);
                value <= ROWS as u32
            }
            _ => {
                let num = f32::from_le_bytes(got);
                peak = peak.max((f64::from(num) - f64::from(f32::from_le_bytes(want))).abs());
                num.is_finite()
            }
        };
        if !valid {
            return Err(format!("invalid atomic rollout {name}[{i}] = {value:#010x}").into());
        }
    }
    if warmup && matches!(name, "contact_count" | "solver_niter" | "nefc") {
        println!(
            "Atomic warmup {name} total {total}, changed {changed}/{} world-steps",
            words.len()
        );
    }
    if warmup && matches!(name, "euler_output_qpos" | "euler_output_qvel" | "qacc") {
        println!(
            "Atomic warmup {name} changed {changed}/{} words, max abs {peak:e}",
            words.len()
        );
    }
    Ok(())
}

#[test]
fn atomic_timings_still_reject_faults_and_clock_drift() {
    let changed = [1.0f32.to_le_bytes()];
    let zero = [[0; WORD]];
    for name in [
        "status_constraints",
        "status_solver",
        "status_collision",
        "euler_output_time",
        "euler_output_overflow",
    ] {
        assert!(check(name, &changed, &zero, false, 100).is_err());
    }
    assert!(check("solver_niter", &[101_u32.to_le_bytes()], &zero, false, 100).is_err());
    assert!(check("qacc", &[f32::NAN.to_le_bytes()], &zero, false, 100).is_err());
    assert!(check("qacc", &changed, &zero, false, 100).is_ok());
}
