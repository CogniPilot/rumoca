// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bounded best-first search over implementations with a fixed dependency graph.
//! Each combination must be legal. Represent copies and serialization in the
//! graph before searching. Changing topology requires a separate candidate.

#[cfg(test)]
mod tests;

use super::{Group, Schedule, ScheduleError, check_edges, schedule};
use std::{
    cmp::Reverse,
    collections::{BTreeMap, BTreeSet},
    fmt,
    rc::Rc,
};

#[derive(Debug, Clone)]
pub struct Variant<R> {
    pub resources: Vec<R>,
    pub duration_ns: u64,
}

#[derive(Debug, Clone)]
pub struct Task<R> {
    pub predecessors: Vec<usize>,
    /// The first choice defines the baseline.
    pub variants: Vec<Variant<R>>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Selection {
    pub choices: Vec<usize>,
    pub schedule: Schedule,
    /// Number of distinct complete assignments scored, including the baseline.
    pub evaluations: usize,
    /// Seed and suffix constructions, including any that reproduced a known assignment.
    pub greedy_passes: usize,
    /// Dependency-only bound, ignoring resource conflicts.
    pub lower_bound_ns: u64,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SearchError {
    EmptyBudget,
    MissingVariant { task: usize },
    Schedule(ScheduleError),
}

impl fmt::Display for SearchError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::EmptyBudget => write!(f, "expected at least one schedule evaluation"),
            Self::MissingVariant { task } => write!(f, "task {task} has no variants"),
            Self::Schedule(e) => e.fmt(f),
        }
    }
}

impl std::error::Error for SearchError {}

impl From<ScheduleError> for SearchError {
    fn from(value: ScheduleError) -> Self {
        Self::Schedule(value)
    }
}

// Earliest finishes and minimum tails ignore resource conflicts. Together they
// give a bound through each task with that task's own duration removed.
fn bounds<R>(tasks: &[Task<R>]) -> Result<(u64, Vec<u64>), SearchError> {
    let mut finish = Vec::with_capacity(tasks.len());
    let mut fastest = Vec::with_capacity(tasks.len());
    for (i, task) in tasks.iter().enumerate() {
        check_edges(i, tasks.len(), &task.predecessors)?;
        if task.variants.iter().any(|v| v.resources.is_empty()) {
            return Err(ScheduleError::MissingResource { group: i }.into());
        }
        let duration = task
            .variants
            .iter()
            .map(|v| v.duration_ns)
            .min()
            .ok_or(SearchError::MissingVariant { task: i })?;
        let start = task
            .predecessors
            .iter()
            .map(|&p| finish[p])
            .max()
            .unwrap_or(0u64);
        finish.push(
            start
                .checked_add(duration)
                .ok_or(ScheduleError::TimeOverflow { group: i })?,
        );
        fastest.push(duration);
    }
    let bound = finish.iter().copied().max().unwrap_or_default();
    let mut tail = vec![0; tasks.len()];
    for (i, task) in tasks.iter().enumerate().rev() {
        // Each sum is part of a complete path bounded by the forward pass.
        let through = tail[i] + fastest[i];
        for &p in &task.predecessors {
            tail[p] = tail[p].max(through);
        }
        finish[i] = finish[i] - fastest[i] + tail[i];
    }
    Ok((bound, finish))
}

// Holding a subset of resources for no longer can only remove ordering
// constraints. Prefer the earlier variant if the reservations are identical.
fn dominated<R: Eq>(task: &Task<R>, index: usize) -> bool {
    let v = &task.variants[index];
    task.variants.iter().enumerate().any(|(i, other)| {
        i != index
            && other.duration_ns <= v.duration_ns
            && other.resources.iter().all(|r| v.resources.contains(r))
            && (other.duration_ns < v.duration_ns
                || i < index
                || v.resources.iter().any(|r| !other.resources.contains(r)))
    })
}

// Keep choices up to and including the edit. Recompute subsequent choices
// because the edit may change when another resource becomes available.
fn greedy<R: Copy + Ord>(tasks: &[Task<R>], prefix: &[usize]) -> Vec<usize> {
    let mut choices = Vec::with_capacity(tasks.len());
    let mut available = BTreeMap::new();
    let mut ends = Vec::with_capacity(tasks.len());
    for (i, task) in tasks.iter().enumerate() {
        let ready = task
            .predecessors
            .iter()
            .map(|&p| ends[p])
            .max()
            .unwrap_or(0u128);
        let finish = |variant: &Variant<R>| {
            let start = variant
                .resources
                .iter()
                .filter_map(|r| available.get(r).copied())
                .fold(ready, u128::max);
            // An overflowing choice must lose to an exact u64::MAX finish.
            start + u128::from(variant.duration_ns)
        };
        let (end, choice) = match prefix.get(i) {
            Some(&j) => (finish(&task.variants[j]), j),
            None => task
                .variants
                .iter()
                .enumerate()
                .map(|(j, v)| (finish(v), j))
                .min()
                .expect("validated alternatives"),
        };
        choices.push(choice);
        ends.push(end);
        for &r in &task.variants[choice].resources {
            available.insert(r, end);
        }
    }
    choices
}

fn score<R: Copy + Ord>(tasks: &[Task<R>], choices: &[usize]) -> Result<Schedule, ScheduleError> {
    let groups: Vec<_> = tasks
        .iter()
        .zip(choices)
        .map(|(task, &choice)| {
            let variant = &task.variants[choice];
            Group {
                predecessors: task.predecessors.clone(),
                resources: variant.resources.clone(),
                duration_ns: Some(variant.duration_ns),
            }
        })
        .collect();
    schedule(&groups)
}

struct Candidates {
    seen: BTreeSet<Rc<[usize]>>,
    pending: BTreeSet<(u64, Rc<[usize]>, Vec<usize>)>,
    best: Option<(Rc<[usize]>, Schedule)>,
    overflow: Option<ScheduleError>,
    budget: usize,
    greedy_passes: usize,
    lower_bound_ns: u64,
}

impl Candidates {
    fn consider<R: Copy + Ord>(
        &mut self,
        tasks: &[Task<R>],
        choices: Vec<usize>,
    ) -> Result<(), ScheduleError> {
        if self.done() || self.seen.contains(choices.as_slice()) {
            return Ok(());
        }
        let choices: Rc<[usize]> = choices.into();
        self.seen.insert(choices.clone());
        // All other errors were ruled out by bounds(). Keep a representable
        // incumbent if a trial overflows, or report the error if none fits.
        let plan = match score(tasks, &choices) {
            Ok(plan) => plan,
            Err(error @ ScheduleError::TimeOverflow { .. }) => {
                self.overflow.get_or_insert(error);
                return Ok(());
            }
            Err(error) => return Err(error),
        };
        let mut path = plan.critical_path.clone();
        path.sort_by_key(|&i| Reverse(tasks[i].variants[choices[i]].duration_ns));
        self.pending
            .insert((plan.makespan_ns, choices.clone(), path));
        if self.improves(plan.makespan_ns) {
            self.best = Some((choices, plan));
        }
        Ok(())
    }

    fn improves(&self, cost: u64) -> bool {
        self.best
            .as_ref()
            .is_none_or(|(_, best)| cost < best.makespan_ns)
    }

    fn done(&self) -> bool {
        self.seen.len() >= self.budget || !self.improves(self.lower_bound_ns)
    }

    fn complete<R: Copy + Ord>(
        &mut self,
        tasks: &[Task<R>],
        prefix: &[usize],
    ) -> Result<(), ScheduleError> {
        if !self.done() && self.greedy_passes < self.budget {
            self.greedy_passes += 1;
            self.consider(tasks, greedy(tasks, prefix))?;
        }
        Ok(())
    }
}

/// Keep the baseline and try an earliest-finish seed. A better assignment
/// must alter a choice on the critical path because all unchanged resource
/// users keep their relative order. Try each such edit with a greedy suffix
/// and by itself, retaining non-improving intermediate states.
///
/// The budget independently caps distinct schedules scored and greedy passes.
/// Only matching the dependency bound certifies optimality here.
pub fn search<R: Copy + Ord>(tasks: &[Task<R>], budget: usize) -> Result<Selection, SearchError> {
    if budget == 0 {
        return Err(SearchError::EmptyBudget);
    }
    let (lower_bound_ns, other) = bounds(tasks)?;
    let mut candidates = Candidates {
        seen: BTreeSet::new(),
        pending: BTreeSet::new(),
        best: None,
        overflow: None,
        budget,
        greedy_passes: 0,
        lower_bound_ns,
    };
    candidates.consider(tasks, vec![0; tasks.len()])?;
    candidates.complete(tasks, &[])?;
    while !candidates.done() {
        let Some((_, parent, path)) = candidates.pending.pop_first() else {
            break;
        };
        let changes = path
            .into_iter()
            .flat_map(|i| (0..tasks[i].variants.len()).map(move |v| (i, v)))
            .filter(|&(i, v)| v != parent[i]);
        for (i, v) in changes {
            if candidates.done() {
                break;
            }
            let cost = other[i].checked_add(tasks[i].variants[v].duration_ns);
            if !cost.is_some_and(|c| candidates.improves(c)) || dominated(&tasks[i], v) {
                continue;
            }
            let mut choices = parent.to_vec();
            choices[i] = v;
            if i + 1 < tasks.len() {
                candidates.complete(tasks, &choices[..=i])?;
            }
            candidates.consider(tasks, choices)?;
        }
    }
    let (choices, schedule) = candidates
        .best
        .ok_or_else(|| candidates.overflow.expect("baseline was evaluated"))?;
    Ok(Selection {
        choices: choices.to_vec(),
        schedule,
        evaluations: candidates.seen.len(),
        lower_bound_ns,
        greedy_passes: candidates.greedy_passes,
    })
}
