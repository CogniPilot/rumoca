// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::*;
use std::time::{Duration, Instant};

const CPU: u8 = 0;
const GPU: u8 = 1;
const LINK: u8 = 2;

fn task(predecessors: &[usize], options: &[(u64, &[u8])]) -> Task<u8> {
    Task {
        predecessors: predecessors.to_vec(),
        variants: options
            .iter()
            .map(|&(duration_ns, resources)| Variant {
                duration_ns,
                resources: resources.to_vec(),
            })
            .collect(),
    }
}

#[test]
fn empty_deployment_is_valid_but_search_requires_a_budget_and_legal_choices() {
    let empty = search::<u8>(&[], 1).unwrap();
    assert!(empty.choices.is_empty());
    assert_eq!(empty.schedule, schedule::<u8>(&[]).unwrap());
    assert!(search(&[task(&[], &[(1, &[CPU])])], 0).is_err());
    assert!(search(&[task(&[], &[])], 1).is_err());
    assert_eq!(
        search(&[task(&[], &[(1, &[CPU]), (2, &[])])], 1),
        Err(SearchError::Schedule(ScheduleError::MissingResource {
            group: 0
        }))
    );
    assert!(search(&[task(&[0], &[(1, &[CPU])])], 1).is_err());
}

#[test]
fn exact_maximum_beats_an_overflowing_baseline() {
    let tasks = [
        task(&[], &[(1, &[GPU])]),
        task(&[], &[(u64::MAX, &[GPU]), (u64::MAX, &[CPU])]),
    ];
    let overflow = Err(SearchError::Schedule(ScheduleError::TimeOverflow {
        group: 1,
    }));
    assert_eq!(search(&tasks, 1), overflow);
    let result = search(&tasks, 2).unwrap();
    assert_eq!(result.choices, [0, 1]);
    assert_eq!(result.evaluations, 2);
    assert_eq!(result.schedule.makespan_ns, u64::MAX);
    let mut serial = tasks;
    serial[1].predecessors.push(0);
    assert_eq!(search(&serial, 24), overflow);
}

#[test]
fn a_dominated_alternative_may_repeat_resources() {
    let task = task(
        &[],
        &[
            (2, &[GPU, GPU]),
            (2, &[CPU, GPU]),
            (2, &[GPU]),
            (1, &[LINK]),
        ],
    );
    assert!(!dominated(&task, 0));
    assert!(dominated(&task, 1));
    assert!(dominated(&task, 2));
    assert!(!dominated(&task, 3));
}

#[test]
fn reassignment_rebuilds_later_choices_before_scoring_the_isolated_edit() {
    let tasks = fixture(27);
    assert_eq!(search(&tasks, 2).unwrap().schedule.makespan_ns, 46);
    let result = search(&tasks, 24).unwrap();
    assert_eq!(result.choices, [0, 1, 1, 1, 0, 0]);
    assert_eq!(result.schedule.makespan_ns, 32);
    assert_eq!(search(&tasks, 24).unwrap(), result);
}

#[test]
fn local_change_can_free_the_gpu_for_a_longer_parallel_branch() {
    let tasks = [
        task(&[], &[(6, &[GPU]), (8, &[CPU])]),
        task(&[], &[(9, &[GPU])]),
        task(&[0, 1], &[(4, &[CPU]), (2, &[GPU])]),
    ];
    let baseline = search(&tasks, 1).unwrap();
    assert_eq!(baseline.evaluations, 1);
    assert_eq!(baseline.choices, [0, 0, 0]);
    assert_eq!(baseline.schedule.makespan_ns, 19);

    let greedy = search(&tasks, 2).unwrap();
    assert_eq!(greedy.evaluations, 2);
    assert_eq!(greedy.choices, [0, 0, 1]);
    assert_eq!(greedy.schedule.makespan_ns, 17);

    let improved = search(&tasks, 24).unwrap();
    assert_eq!(improved.choices, [1, 0, 1]);
    assert_eq!(improved.schedule.makespan_ns, 11);
    assert_eq!(improved.schedule.critical_path, [1, 2]);
}

#[test]
fn keep_the_baseline_when_greedy_delays_a_later_task() {
    let tasks = [
        task(&[], &[(4, &[CPU]), (2, &[GPU])]),
        task(&[], &[(8, &[GPU])]),
    ];
    let result = search(&tasks, 2).unwrap();
    assert_eq!(result.choices, [0, 0]);
    assert_eq!(result.schedule.makespan_ns, 8);
}

#[test]
fn greedy_waits_for_all_resources_and_predecessors() {
    // Task 2 can use the CPU while the GPU is busy. Task 3 would also
    // prefer the CPU if it could start before task 0 completes.
    let tasks = [
        task(&[], &[(9, &[GPU])]),
        task(&[], &[(4, &[CPU])]),
        task(&[1], &[(1, &[LINK, GPU]), (3, &[CPU, LINK])]),
        task(&[0], &[(5, &[CPU]), (4, &[GPU])]),
    ];
    let result = search(&tasks, 2).unwrap();
    assert_eq!(result.choices, [0, 0, 1, 1]);
    assert_eq!(result.schedule.groups[2].start_ns, 4);
    assert_eq!(result.schedule.groups[3].start_ns, 9);
    assert_eq!(result.schedule.makespan_ns, 13);
}

// Use the public fixed-order scheduler to check each assignment independently
// of the search's candidate generation, pruning and tie breaking.
fn replay(tasks: &[Task<u8>], choices: &[usize]) -> Schedule {
    assert_eq!(tasks.len(), choices.len());
    let groups: Vec<_> = tasks
        .iter()
        .zip(choices)
        .map(|(task, &choice)| {
            let variant = &task.variants[choice];
            Group {
                duration_ns: Some(variant.duration_ns),
                resources: variant.resources.clone(),
                predecessors: task.predecessors.clone(),
            }
        })
        .collect();
    schedule(&groups).unwrap()
}

fn exhaustive(tasks: &[Task<u8>]) -> (u64, usize) {
    let count = tasks.iter().map(|task| task.variants.len()).product();
    let mut choices = vec![0; tasks.len()];
    let mut best = u64::MAX;
    for mut index in 0..count {
        for (task, choice) in tasks.iter().zip(&mut choices) {
            *choice = index % task.variants.len();
            index /= task.variants.len();
        }
        best = best.min(replay(tasks, &choices).makespan_ns);
    }
    (best, count)
}

// The seed fixes both the DAG and placement costs. Alternating two and
// three variants gives exactly 216 assignments per six-task case.
fn fixture(mut seed: u32) -> Vec<Task<u8>> {
    const PLACEMENTS: [&[u8]; 5] = [&[CPU], &[GPU], &[LINK], &[CPU, LINK], &[GPU, LINK]];
    let mut draw = |limit: usize| {
        seed = seed.wrapping_mul(1_664_525).wrapping_add(1_013_904_223);
        (seed >> 8) as usize % limit
    };
    let mut tasks = Vec::new();
    for i in 0..6 {
        let predecessors: Vec<_> = (0..i).filter(|_| draw(4) == 0).collect();
        let offset = draw(PLACEMENTS.len());
        let variants: Vec<_> = (0..2 + i % 2)
            .map(|j| {
                let placement = PLACEMENTS[(offset + j) % PLACEMENTS.len()];
                (1 + draw(25) as u64, placement)
            })
            .collect();
        tasks.push(task(&predecessors, &variants));
    }
    tasks
}

#[derive(Default)]
struct Metrics {
    evaluations: usize,
    greedy_passes: usize,
    optimal: usize,
    sum_gap: f64,
    max_gap: f64,
    elapsed: Duration,
}

impl Metrics {
    fn record(&mut self, selection: &Selection, optimum: u64) {
        let span = selection.schedule.makespan_ns;
        assert!(selection.lower_bound_ns <= optimum && optimum <= span);
        let gap = (span - optimum) as f64 / optimum as f64;
        self.evaluations += selection.evaluations;
        self.greedy_passes += selection.greedy_passes;
        self.optimal += usize::from(span == optimum);
        self.sum_gap += gap;
        self.max_gap = self.max_gap.max(gap);
    }
}

#[test]
fn compare_bounded_search_with_exhaustive_assignments() {
    compare(1..=64);
    compare(65..=576);
}

fn compare(seeds: std::ops::RangeInclusive<u32>) {
    let cases = seeds.clone().count();
    let mut results = [2, 24, 96].map(|budget| (budget, Metrics::default()));
    let mut oracle_evaluations = 0;
    let mut oracle_elapsed = Duration::ZERO;
    for seed in seeds.clone() {
        let tasks = fixture(seed);
        let start = Instant::now();
        let (optimum, count) = exhaustive(&tasks);
        oracle_elapsed += start.elapsed();
        oracle_evaluations += count;
        let mut incumbent = replay(&tasks, &[0; 6]).makespan_ns;
        for (budget, metrics) in &mut results {
            let start = Instant::now();
            let selection = search(&tasks, *budget).unwrap();
            metrics.elapsed += start.elapsed();
            assert!((1..=*budget).contains(&selection.evaluations));
            assert!(selection.greedy_passes <= *budget);
            assert_eq!(selection.schedule, replay(&tasks, &selection.choices));
            assert!(
                selection.schedule.makespan_ns <= incumbent,
                "seed {seed}, budget {budget}"
            );
            incumbent = selection.schedule.makespan_ns;
            metrics.record(&selection, optimum);
        }
    }
    assert_eq!(oracle_evaluations, cases * 216);
    eprintln!("seeds {seeds:?}, exhaustive {oracle_evaluations} evaluations in {oracle_elapsed:?}");
    for (budget, metrics) in results {
        eprintln!(
            "budget {budget}, optimal {}/{cases}, mean gap {:.3}%, max gap {:.3}%, \
             {} evaluations, {} greedy passes, total planner time {:?}",
            metrics.optimal,
            100.0 * metrics.sum_gap / cases as f64,
            100.0 * metrics.max_gap,
            metrics.evaluations,
            metrics.greedy_passes,
            metrics.elapsed,
        );
    }
}
