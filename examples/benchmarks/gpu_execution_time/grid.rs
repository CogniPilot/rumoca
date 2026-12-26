// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::ProbeGrid_ode as model;

struct Grid([f64; model::Y_LEN]);

impl Grid {
    fn get(&self, name: &str) -> f64 {
        self.0[model::y_slot(name).unwrap_or_else(|| panic!("missing output {name}"))]
    }
}

fn grid(changes: &[(&str, f64)]) -> Grid {
    let mut p = model::DEFAULT_P;
    let baseline = [
        ("groups", 1.),
        ("lanes", 32.),
        ("groupsPerBlock", 1.),
        ("points", 32.),
        ("registers", 32.),
        ("residentLimit", 16.),
        ("clockGHz", 1.),
        ("fp32", 1.),
        ("int32", 0.),
        ("fp64", 0.),
        ("other", 0.),
        ("dependencyCycles", 0.),
        ("sustainedFraction", 1.),
        ("missFraction", 1.),
        ("globalSectors", 0.),
        ("sharedBytes", 0.),
        ("barriers", 0.),
        ("barrierCycles", 0.),
        ("dispatchNs", 0.),
    ];
    for &(name, value) in baseline.iter().chain(changes) {
        p[model::p_slot(name).unwrap_or_else(|| panic!("missing input {name}"))] = value;
    }
    model::init_params(&mut p).unwrap();
    let mut y = [0.0; model::Y_LEN];
    model::refresh_algebraics(0., &mut y, &p).unwrap();
    assert!(y.iter().all(|v| v.is_finite()));
    Grid(y)
}

fn check_masks() {
    for lanes in [1, 2, 4, 8, 16, 32, 64, 96, 128] {
        for points in [1, 3, 24, 31, 32, 33, 35, 64, 131] {
            for (groups, per_block) in [(1, 1), (3, 8), (9, 4), (18, 8)] {
                let candidate = grid(&[
                    ("groups", groups as f64),
                    ("groupsPerBlock", per_block as f64),
                    ("lanes", lanes as f64),
                    ("points", points as f64),
                ]);
                // Independent enumeration of the set of executing warp instructions.
                let mut issued = std::collections::BTreeSet::new();
                for g in 0..groups {
                    for point in 0..points {
                        let thread = g % per_block * lanes + point % lanes;
                        issued.insert((g / per_block, thread / 32, point / lanes));
                    }
                }
                assert_eq!(candidate.get("warpIterations"), issued.len() as f64);
                assert_eq!(
                    candidate.get("utilization"),
                    (groups * points) as f64 / (issued.len() * 32) as f64
                );
            }
        }
    }
}

pub(super) fn check() {
    check_masks();
    let partial = grid(&[("points", 35.)]);
    assert_eq!(partial.get("utilization"), 35. / 64.);
    assert_eq!(partial.get("issueNs"), 2.);
    assert_eq!(grid(&[("lanes", 3.)]).get("estimatedNs"), -1.);
    assert_eq!(grid(&[("lanes", 1056.)]).get("resident"), 0.);
    assert_eq!(grid(&[("registers", 256.)]).get("resident"), 0.);
    assert_eq!(grid(&[("registers", 255.)]).get("resident"), 8.);
    assert_eq!(grid(&[("sharedBytes", 24. * 1024.)]).get("resident"), 4.);
    assert_eq!(
        grid(&[("sharedBytes", 24. * 1024. + 1.)]).get("resident"),
        3.
    );
    assert_eq!(
        grid(&[("sharedBytes", 99. * 1024. + 1.)]).get("resident"),
        0.
    );
    assert_eq!(grid(&[("int32", 2.)]).get("issueNs"), 4.);
    assert_eq!(grid(&[("fp64", 1.)]).get("issueNs"), 16.);
    assert_eq!(grid(&[("globalSectors", 936.)]).get("memoryNs"), 32.);
    for (blocks, waves) in [(1312., 1.), (1313., 2.)] {
        let test = grid(&[("groups", blocks), ("dependencyCycles", 25.)]);
        assert_eq!(test.get("waves"), waves);
        assert_eq!(test.get("estimatedNs"), waves * 25.);
    }
    println!(
        "Compiled SIMT grid passed lane masks, mixed issue, waves, occupancy and sector checks"
    );
}
