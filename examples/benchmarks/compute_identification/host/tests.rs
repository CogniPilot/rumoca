// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{features, grid, initialize_fit};

struct Probe([f64; grid::Y_LEN]);

impl Probe {
    fn new(groups: u32, points: u32, lanes: u32) -> Self {
        let mut p = grid::DEFAULT_P;
        for (key, v) in [
            ("groups", f64::from(groups)),
            ("points", f64::from(points)),
            ("lanes", f64::from(lanes)),
            ("depth", 32.),
            ("threads", 128.),
            ("registers", 13.),
            ("sharedBytes", 0.),
            ("residentLimit", 12.),
            ("clockGHz", 1.9),
            ("dispatchNs", 1000.),
        ] {
            p[grid::p_slot(key).unwrap()] = v;
        }
        grid::init_params(&mut p).unwrap();
        let mut y = [0.; grid::Y_LEN];
        grid::refresh_algebraics(0., &mut y, &p).unwrap();
        Self(y)
    }

    fn slot<const N: usize>(&self, name: &str) -> &[f64; N] {
        let i = grid::y_slot(name).unwrap();
        self.0[i..i + N].try_into().unwrap()
    }

    fn get(&self, name: &str) -> f64 {
        self.slot::<1>(name)[0]
    }
}

#[test]
fn setup_counts_early_exits_only_once() {
    let sparse = Probe::new(1, 32, 32);
    let repeated = Probe::new(1, 96, 32);
    let full = Probe::new(4, 96, 32);
    assert!(sparse.get("grid.setupCost") > 0.);
    assert_eq!(sparse.get("grid.setupCost"), repeated.get("grid.setupCost"));
    assert_eq!(full.get("grid.setupCost"), 0.);
}

#[test]
fn one_block_tail_exposes_latency_after_a_saturated_wave() {
    let single = Probe::new(1, 128, 128);
    let blocks = single.get("grid.waveCapacity") as u32;
    let full = Probe::new(blocks, 128, 128);
    let tail = Probe::new(blocks + 1, 128, 128);
    let extra = tail.get("grid.serviceDuration") - full.get("grid.serviceDuration");
    assert!((extra - single.get("grid.serviceDependency")).abs() < 1e-8);
    assert_eq!(full.get("grid.roundFill"), 1.);
    assert!(tail.get("grid.roundFill") < 1.);
}

#[test]
fn strided_teams_expose_more_pressure_without_more_dram_bytes() {
    let narrow = Probe::new(4096, 256, 8);
    let wide = Probe::new(4096, 256, 32);
    assert_eq!(narrow.get("memoryNs"), wide.get("memoryNs"));
    assert!(narrow.get("grid.serviceMemory") > wide.get("grid.serviceMemory"));
}

#[test]
fn calibration_changes_the_basis_and_preserves_both_controls() {
    let probe = Probe::new(4096, 32, 128);
    let projection = initialize_fit::apply(1.).unwrap().0.try_into().unwrap();
    let evaluate = |service: &[f64; 11]| {
        features::apply(
            probe.slot("shape"),
            probe.get("issueNs"),
            probe.get("memoryNs"),
            probe.get("dependencyNs"),
            1000.,
            &projection,
            service,
        )
        .unwrap()
    };
    let (x, h, base) = evaluate(probe.slot("service"));
    let (plain, projection_only, _) = evaluate(&[0.; 11]);
    assert_eq!(base, probe.get("estimatedNs"));
    assert_eq!(h, projection_only);
    assert!(x[28] > 0.);
    assert_eq!(plain[28], 0.);
}
