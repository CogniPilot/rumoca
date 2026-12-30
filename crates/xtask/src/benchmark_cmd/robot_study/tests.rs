// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{Args, Engine, Method, Plan, Robot, Scale};
use std::collections::BTreeSet;

#[test]
fn single_device_smoke() {
    let plan = Plan::new(&Args {
        smoke: true,
        robot: vec![Robot::G1],
        ..Default::default()
    })
    .unwrap();
    assert_eq!(plan.cases.len(), 3);
    assert!(plan.cases.iter().all(|c| c.worlds == 1));
}

#[test]
fn plan_preserves_the_six_tasks_and_both_scales() {
    let plan = Plan::new(&Args::default()).unwrap();
    let mut names = BTreeSet::new();
    for case in &plan.cases {
        assert!(names.insert(case.id()));
        assert!(!plan.gaps.iter().any(|g| g.robot == case.robot
            && g.method == case.method
            && case.engines.contains(&g.engine)));
    }
    assert_eq!(plan.cases.len(), 42);
    for (robot, batch, gradient) in [
        (Robot::Agibot, 8192, 2560),
        (Robot::Microduck, 8192, 512),
        (Robot::G1, 4096, 2560),
    ] {
        for n in [1, batch] {
            let c = plan
                .cases
                .iter()
                .find(|c| c.robot == robot && c.method == Method::Ppo && c.worlds == n)
                .unwrap();
            assert_eq!(c.seeds.len(), 8);
            let reference = if robot == Robot::G1 {
                Engine::Nabla
            } else {
                Engine::Warp
            };
            assert_eq!(c.engines, [Engine::Rumoca, reference]);
        }
        for n in [1, gradient] {
            let cases: Vec<_> = plan
                .cases
                .iter()
                .filter(|c| c.robot == robot && c.method == Method::NablaPo && c.worlds == n)
                .collect();
            assert_eq!(cases.len(), 6);
            for (i, pair) in cases.as_chunks::<2>().0.iter().enumerate() {
                assert_eq!(pair[0].seeds, [i as u64]);
                assert_eq!(pair[1].seeds, pair[0].seeds);
                let order = [Engine::Nabla, Engine::Rumoca];
                assert_eq!(pair[0].engines, [order[i % 2]]);
                assert_eq!(pair[1].engines, [order[1 - i % 2]]);
                assert_eq!(pair[0].decisions(false), pair[1].decisions(false));
            }
        }
    }
}

#[test]
fn mapped_capacity_is_separate_from_shared_evaluation() {
    let mut args = Args {
        native_only: true,
        carry_worlds: Some(5632),
        scale: Some(Scale::Batch),
        mapped_replay: true,
        ..Args::default()
    };
    let plan = Plan::new(&args).unwrap();
    assert_eq!(plan.cases.len(), 6);
    assert!(
        plan.cases.iter().all(|c| c.engines == [Engine::Rumoca]
            && c.worlds == 5632
            && c.robot != Robot::Microduck)
    );
    args.scale = Some(Scale::Both);
    assert!(Plan::new(&args).is_err());
}

#[test]
fn reject_ignored_or_duplicate_seed_options() {
    let mut args = Args {
        method: vec![Method::Ppo, Method::Ppo],
        carry_seeds: vec![1337],
        ..Args::default()
    };
    assert!(Plan::new(&args).is_err());
    args.method = vec![Method::NablaPo];
    args.carry_seeds = vec![5, 6, 5];
    assert!(Plan::new(&args).is_err());
}
