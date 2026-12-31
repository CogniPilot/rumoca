// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{
    Result,
    data::{self, Device, Entry, Key, Series},
    launch_contrast, launch_cost, launch_curve,
    model::{Method, Model},
    propose, validate,
};
use rumoca_phase_schedule::worksharing::{cyclic::Cyclic, grid::Domain};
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
        cyclic: None,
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
        65.0, 32., 4., 48., 4., 16., 65536., 65536., 22., 0., 0., 1000., 0., 13.,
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
        287., 32., 4., 48., 1., 16., 65536., 65536., 22., 0., 0., 1000., 0., 13.,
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

#[test]
fn cyclic_cost_covers_all_passes_at_fixed_residency() {
    // One world on one SM. Four groups per block, four partitions.
    // Eight row groups take eight serial visits at a stride of one
    // group and two visits at a stride of four groups.
    let shape = [
        256., 32., 1., 48., 4., 16., 65536., 65536., 22., 0., 0., 1000., 128., 1.,
    ];
    let (_, issue) = launch_contrast::apply(&shape, &[1., 4.], &[12., 12.]).unwrap();
    assert!((issue - 0.25).abs() < 1e-12);
    let (basis, issue) = launch_contrast::apply(&shape, &[2., 2.], &[12., 12.]).unwrap();
    assert_eq!(basis, [0.; 32]);
    assert_eq!(issue, 1.);
}

#[test]
fn plan_keeps_stride_distinct_from_block_width() -> Result<()> {
    let mut base = specimen(&[(2, 100)]);
    let (key, series) = base.iter_mut().next().unwrap();
    let grid = Cyclic::new(13, 300, 1, 32, 128).unwrap();
    series.entry.cyclic = Some(grid);
    series.entry.domain = grid.domain();
    series.entry.baseline = 2;
    series.entry.residency = BTreeMap::from([(1, 12), (2, 12), (3, 12)]);
    let mut target = Vec::new();
    super::write_rule(&mut target, key, series, 3)?;
    let text = String::from_utf8(target)?;
    assert!(text.contains("threads = 128, groups = 3, team_size = 1"));
    assert!(text.contains("baseline = 2, teams = 3900"));
    Ok(())
}

#[test]
fn one_favorable_width_cannot_change_the_launch_policy() -> Result<()> {
    let a = [0.08, 0.01, 0.10, 0.10, 0.10, 0.10, 0.10];
    let b = [0.08, 0.09, 0.10, 0.10, 0.10, 0.10, 0.10];
    assert_eq!(super::model::select_method(&[a, b, b])?.0, 0);
    assert_eq!(super::model::select_method(&[a, b, a])?.0, 1);
    assert!(super::model::select_method(&[a]).is_err());
    assert!(super::model::select_method(&[a, [f64::NAN; 7]]).is_err());
    Ok(())
}

#[test]
fn validation_can_only_veto_an_existing_proposal_in_its_own_mode() {
    let mut checks = super::Checks::new();
    checks
        .entry("deterministic".into())
        .or_default()
        .observe(555., 655., 630.);
    checks
        .entry("nondeterministic".into())
        .or_default()
        .observe(555., 655., 556.);
    assert!(checks["deterministic"].accepts());
    assert!(!checks["nondeterministic"].accepts());
    assert!(!super::Check::default().accepts());
}

#[test]
fn drift_guard_compares_ordered_thirds_before_sorting() -> Result<()> {
    let mut samples = specimen(&[(128, 100)]);
    let series = samples.values_mut().next().unwrap();
    assert_eq!(series.windows(128)?, [0.; 3]);
    assert!(series.windows(64).is_err());
    series
        .samples
        .insert(64, vec![90, 300, 88, 12, 11, 10, 109, 108, 110, 111]);
    let thirds = series.windows(64)?;
    assert_eq!(thirds, [90., 11., 109.5]);
    let (cost, guard) = launch_cost::apply(0.9, 0.2, 1., &[100.; 3], &thirds).unwrap();
    assert_eq!(guard, 1.095);
    assert_eq!(cost, guard);
    Ok(())
}

#[test]
fn short_or_unseen_measurements_retain_the_prediction_penalty() {
    for (control, observed) in [
        ([0.; 3], [90.; 3]),
        ([100.; 3], [0.; 3]),
        ([0.; 3], [0.; 3]),
    ] {
        let (cost, guard) = launch_cost::apply(0.9, 0.2, 1., &control, &observed).unwrap();
        assert_eq!(guard, 0.);
        assert!((cost - 0.9 * 0.4_f64.exp()).abs() < 1e-12);
    }
}

#[test]
fn measured_curve_knots_retain_the_more_conservative_ratio() {
    for (pooled, observation, bound) in [(0.94, 91., 0.94), (0.89, 91., 0.91), (1., 100., 1.)] {
        let (cost, guard) =
            launch_cost::apply(pooled, 0.2, 1., &[100.; 3], &[observation; 3]).unwrap();
        assert_eq!(cost, bound);
        assert_eq!(guard, observation / 100.);
    }
}
