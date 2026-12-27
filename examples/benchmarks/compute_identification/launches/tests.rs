// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{
    Result,
    data::{self, Device, Entry, Key, Series},
    launch_contrast, launch_curve,
    model::{Method, Model},
    propose, validate,
};
use rumoca_pass_schedule::worksharing::grid::Domain;
use std::collections::BTreeMap;

fn specimen(samples: &[(u32, u64)]) -> data::Dataset {
    let entry = Entry {
        worlds: 13,
        device: Device {
            major: 8,
            minor: 0,
            sms: 4,
            warp: 32,
            warps: 48,
            blocks: 16,
            registers: 65536,
            shared: 65536,
        },
        domain: Domain::new(13, 5, 1).unwrap(),
        baseline: 128,
        registers: 22,
        local: 0,
        shared: 0,
        residency: BTreeMap::from([(32, 16), (64, 16), (96, 16), (128, 12), (256, 6)]),
    };
    let samples = samples
        .iter()
        .map(|&(n, t)| (n, vec![t, 1, t, 10000000, t]))
        .collect();
    let key = Key {
        mode: "deterministic".into(),
        symbol: "Probe".into(),
    };
    BTreeMap::from([(key, Series { entry, samples })])
}

#[test]
fn no_change_is_exact_even_with_a_partial_warp_and_an_incomplete_wave() {
    let shape = [
        65.0, 32., 4., 48., 4., 16., 65536., 65536., 22., 0., 0., 1000.,
    ];
    let (basis, issue) = launch_contrast::apply(&shape, &[96., 96.], &[16., 16.]).unwrap();
    assert_eq!(basis, [0.; 32]);
    assert_eq!(issue, 1.);
}

#[test]
fn issue_counts_include_the_last_partial_wave() {
    // 9 warps across 4 SMs, one partition per SM. The busiest SM runs
    // 3 issue rounds at 32 threads, 4 at 64 threads (two two-warp blocks).
    let shape = [
        287., 32., 4., 48., 1., 16., 65536., 65536., 22., 0., 0., 1000.,
    ];
    let (_, issue) = launch_contrast::apply(&shape, &[32., 64.], &[2., 2.]).unwrap();
    assert!((issue - 4. / 3.).abs() < 1e-12);
}

#[test]
fn local_curve_recovers_calibration_and_interpolates_logarithmically() {
    let lower = [32., 2., 1., 1., 1.];
    let upper = [128., 8., 1., 1., 1.];
    let (center,) = launch_curve::apply(&lower, &upper, &[64., 1., 1., 1.]).unwrap();
    assert!((center[0] - 4.).abs() < 1e-12);
    let (exact,) = launch_curve::apply(&lower, &lower, &[32., 1., 1., 1.]).unwrap();
    assert_eq!(exact, [2.; 3]);
}

#[test]
fn unchanged_work_does_not_create_a_target_rule() -> Result<()> {
    let base = specimen(&[(128, 100)]);
    let training = specimen(&[(32, 100), (64, 100), (256, 100)]);
    data::check(&base, &training)?;
    let predictor = Model::fit(&base, &training, 4)?;
    assert_eq!(predictor.method, Method::Constant);
    let mut target = Vec::new();
    propose(
        &predictor,
        &base,
        "deterministic",
        &mut target,
        &mut Vec::new(),
    )?;
    assert_eq!(String::from_utf8(target)?.trim(), "[deterministic]");
    Ok(())
}

#[test]
fn a_holdout_cannot_reuse_a_calibration_width() -> Result<()> {
    let base = specimen(&[(128, 100)]);
    let training = specimen(&[(32, 20), (64, 55), (256, 180)]);
    let predictor = Model::fit(&base, &training, 4)?;
    assert!(validate(&predictor, &base, &training, &mut Vec::new()).is_err());
    Ok(())
}

#[test]
fn mixing_occupancy_curves_or_modes_fails_before_fitting() {
    let base = specimen(&[(128, 100)]);
    let mut training = specimen(&[(32, 80), (64, 110)]);
    training
        .values_mut()
        .next()
        .unwrap()
        .entry
        .residency
        .insert(64, 12);
    assert!(data::check(&base, &training).is_err());
    let mut atomic = specimen(&[(32, 80), (64, 110)]);
    let (mut key, series) = atomic.pop_first().unwrap();
    key.mode = "nondeterministic".to_string();
    atomic.insert(key, series);
    assert!(data::check(&base, &atomic).is_err());
}
