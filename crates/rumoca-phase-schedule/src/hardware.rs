// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Model-independent, calibrated execution costs. The host supplies observations
//! and fits (e.g. the generated Modelica identification functions). No device
//! discovery, timers, driver dependencies or model IDs belong in this pass.
use crate::graph::{Device, Op, Prices, Work};
use crate::sequence::{self, Step};
use std::{collections::BTreeMap, ops::Range};

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Task {
    Compute(Device, Op, u32),
    Copy(Device, Device),
}

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Reduction {
    #[default]
    Ordered,
    FixedTree,
    Atomic,
}

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct Kernel {
    pub threads: u32,
    pub tile: u32,
    pub lanes: u32,
    pub stride: u32,
    pub reduction: Reduction,
}

/// One warmed execution. The size coordinate is bytes for memory and
/// transfers, multiply-add count for a matrix product, elements otherwise.
#[derive(Debug, Clone, Copy)]
pub struct Observation {
    pub task: Task,
    pub kernel: Kernel,
    pub size: u64,
    pub ns: f64,
    pub p95_ns: Option<f64>,
}

/// Each fit is for one instruction family, precision and implementation.
/// A curve must decline requests outside its supported domain.
pub trait Curve {
    fn fit(rows: &[(u64, f64)]) -> Self;
    fn estimate_ns(&self, size: u64) -> Option<f64>;
}

struct Distribution<C> {
    typical: C,
    slow: Option<C>,
}

/// Reusable on any graph with the same numerical and timing boundaries.
pub struct Hardware<C> {
    curves: BTreeMap<Task, BTreeMap<Kernel, Distribution<C>>>,
}

#[derive(Debug, Clone, Copy)]
pub struct Estimate {
    pub kernel: Kernel,
    pub ns: u64,
    /// Sensitivity to slow primitives. Summing these is not a graph percentile.
    pub slow_ns: Option<u64>,
}

fn nanos(ns: f64) -> Option<u64> {
    (ns.is_finite() && ns > 0. && ns < u64::MAX as f64).then(|| ns.round().max(1.) as u64)
}

impl<C: Curve> Hardware<C> {
    pub fn fit(rows: impl IntoIterator<Item = Observation>) -> Self {
        let mut groups = BTreeMap::new();
        for row in rows {
            if row.size > 0 && nanos(row.ns).is_some() {
                groups
                    .entry((row.task, row.kernel))
                    .or_insert_with(Vec::new)
                    .push(row);
            }
        }
        let mut curves = BTreeMap::new();
        for ((task, kernel), samples) in groups {
            let mut center = Vec::new();
            let mut tail = Vec::new();
            for s in samples {
                center.push((s.size, s.ns));
                let valid = s.p95_ns.filter(|&x| x >= s.ns && nanos(x).is_some());
                tail.extend(valid.map(|t| (s.size, t)));
            }
            let fit = Distribution {
                typical: C::fit(&center),
                slow: (center.len() == tail.len()).then(|| C::fit(&tail)),
            };
            curves
                .entry(task)
                .or_insert_with(BTreeMap::new)
                .insert(kernel, fit);
        }
        Self { curves }
    }

    pub fn prices(&self, order: Reduction) -> Profile<'_, C> {
        Profile {
            hardware: self,
            order,
        }
    }

    /// Interchangeable variants are compared only within one admitted task.
    pub fn variants(&self, task: Task, size: u64) -> impl Iterator<Item = Estimate> + '_ {
        self.curves
            .get(&task)
            .into_iter()
            .flatten()
            .filter_map(move |(&kernel, curve)| {
                let ns = nanos(curve.typical.estimate_ns(size)?)?;
                let slow_ns = curve
                    .slow
                    .as_ref()
                    .and_then(|c| nanos(c.estimate_ns(size)?))
                    .map(|slow| slow.max(ns));
                Some(Estimate {
                    kernel,
                    ns,
                    slow_ns,
                })
            })
    }
}

pub struct Profile<'a, C> {
    hardware: &'a Hardware<C>,
    order: Reduction,
}

impl<C: Curve> Profile<'_, C> {
    pub fn copy(&self, from: Device, to: Device, bytes: u64) -> Option<Estimate> {
        if bytes == 0 || from == to {
            return Some(Estimate {
                kernel: Kernel::default(),
                ns: 0,
                slow_ns: Some(0),
            });
        }
        self.hardware
            .variants(Task::Copy(from, to), bytes)
            .min_by_key(|v| v.ns)
    }

    pub fn price(&self, device: Device, work: Work) -> Option<Estimate> {
        let Work { op, count, bits } = work;
        if count == 0 || bits == 0 || op == Op::Unknown {
            return None;
        }
        let (family, width, size, repeats) = match op {
            Op::Matmul { side } => (
                Op::Matmul { side: 0 },
                bits,
                u64::from(side).checked_pow(3)?,
                count,
            ),
            Op::Read | Op::Stride | Op::Chase => {
                (op, 0, count.checked_mul(u64::from(bits).div_ceil(8))?, 1)
            }
            _ => (op, bits, count, 1),
        };
        let task = Task::Compute(device, family, width);
        self.hardware
            .variants(task, size)
            .filter(|v| v.kernel.reduction <= self.order && v.kernel.stride <= 1)
            // The measured GPU product dispatches full square workgroups.
            // A partial group needs its own padded or bounds-checked kernel.
            .filter(|v| match (device, op) {
                (Device::Gpu, Op::Matmul { side }) => {
                    v.kernel.lanes > 0 && side.is_multiple_of(v.kernel.lanes)
                }
                _ => true,
            })
            .filter_map(|mut v| {
                // A per-block reduction has not produced a scalar until the
                // last pass. Every pass must have a measured layout.
                if op == Op::Sum && v.kernel.threads > 0 {
                    v = self.reduce(task, size, v)?;
                }
                v.ns = v.ns.checked_mul(repeats)?;
                v.slow_ns = v.slow_ns.and_then(|t| t.checked_mul(repeats));
                Some(v)
            })
            .min_by_key(|v| v.ns)
    }

    /// Select a complete same-device implementation and visit its kernels
    /// in execution order. A missing measurement excludes just that option.
    pub fn implementation(
        &self,
        device: Device,
        work: Work,
        mut emit: impl FnMut(Work, Estimate),
    ) -> Option<u64> {
        let Op::Chain { depth } = work.op else {
            let estimate = self.price(device, work)?;
            emit(work, estimate);
            return Some(estimate.ns);
        };
        // Solve admits at most 128 affine iterations with identical literal
        // coefficients and no externally observable intermediate results.
        if !(1..=128).contains(&depth) {
            return None;
        }
        let measured = |op| {
            let item = Work { op, ..work };
            self.price(device, item).map(|estimate| (item, estimate))
        };
        let split = [measured(Op::Multiply), measured(Op::Add)];
        let grouped = (1..=depth)
            .map(|depth| measured(Op::Chain { depth }))
            .collect::<Vec<_>>();
        let width = grouped
            .iter()
            .rposition(Option::is_some)
            .map_or(1, |i| 2 * (i + 1));
        // Count the two arithmetic stages separately so equal costs favor
        // fewer invocations. Only complete multiply/add pairs may be joined.
        let kernel = |span: &Range<usize>| {
            if span.len() == 1 {
                split[span.start % 2]
            } else if span.start.is_multiple_of(2) && span.len().is_multiple_of(2) {
                grouped[span.len() / 2 - 1]
            } else {
                None
            }
        };
        let local = Step::Local {
            key: (),
            ready_after: 0,
            publish: false,
        };
        let steps = vec![local; 2 * grouped.len()];
        let plan = sequence::select(&steps, width, |span| Some(kernel(&span)?.1.ns))?;
        for span in plan.spans() {
            let (item, estimate) = kernel(span)?;
            emit(item, estimate);
        }
        Some(plan.duration_ns())
    }

    fn reduce(&self, task: Task, mut size: u64, mut total: Estimate) -> Option<Estimate> {
        let width = u64::from(total.kernel.threads);
        if width < 2 || !size.is_multiple_of(width) {
            return None;
        }
        while size > width {
            size /= width;
            // Partial workgroups would require a different masked kernel.
            if !size.is_multiple_of(width) {
                return None;
            }
            let next = self
                .hardware
                .variants(task, size)
                .find(|v| v.kernel == total.kernel)?;
            total.ns = total.ns.checked_add(next.ns)?;
            total.slow_ns = total
                .slow_ns
                .zip(next.slow_ns)
                .and_then(|(a, b)| a.checked_add(b));
        }
        Some(total)
    }
}

impl<C: Curve> Prices for Profile<'_, C> {
    fn run(&self, device: Device, work: &[Work]) -> Option<u64> {
        work.iter().try_fold(0u64, |sum, &item| {
            sum.checked_add(self.implementation(device, item, |_, _| {})?)
        })
    }

    fn transfer(&self, from: Device, to: Device, bytes: u64) -> Option<u64> {
        Some(self.copy(from, to, bytes)?.ns)
    }
}

/// Evidence from comparable warmed executions of the *same* implementation.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Deviation {
    pub observed_ns: u64,
    /// Signed fraction of predicted time. Positive means slower than estimated.
    pub relative_error: f64,
    pub warn: bool,
}

/// Alert only after at least five samples, with at least four out of five
/// missing by more than 25% on the same side. Unknown durations and an
/// isolated pause are insufficient evidence to invalidate a profile.
pub fn check_prediction(predicted_ns: u64, samples_ns: &[u64]) -> Option<Deviation> {
    if predicted_ns == 0 || samples_ns.len() < 5 || samples_ns.contains(&0) {
        return None;
    }
    let mut samples = samples_ns.to_vec();
    let observed_ns = crate::calibration::median(&mut samples);
    let relative_error = observed_ns as f64 / predicted_ns as f64 - 1.;
    let expected = u128::from(predicted_ns);
    let slower = samples
        .iter()
        .filter(|&&n| u128::from(n) * 4 > expected * 5)
        .count();
    let faster = samples
        .iter()
        .filter(|&&n| u128::from(n) * 4 < expected * 3)
        .count();
    let warn = slower.max(faster) >= samples.len() - samples.len() / 5;
    Some(Deviation {
        observed_ns,
        relative_error,
        warn,
    })
}

#[cfg(test)]
mod tests;
