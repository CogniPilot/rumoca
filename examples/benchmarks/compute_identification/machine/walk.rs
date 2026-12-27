// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! First touch each allocation on its owner core and keep peers running until the last timer stops.

use super::{
    Result, cases,
    topology::{self, Cpu},
};
use std::{
    hint::black_box,
    io::Write,
    sync::{
        Barrier,
        atomic::{AtomicBool, AtomicUsize, Ordering},
    },
    thread,
    time::Instant,
};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Access {
    Chase,
    Stream,
    Strided,
}

impl Access {
    fn name(self) -> &'static str {
        match self {
            Self::Chase => "chase",
            Self::Stream => "stream",
            Self::Strided => "strided",
        }
    }
}

struct Walk {
    data: Vec<usize>,
    stride: usize,
    start: usize,
}

impl Walk {
    fn new(bytes: usize, line: usize, seed: u64) -> Self {
        let stride = line / size_of::<usize>();
        let mut indices: Vec<_> = (0..bytes / line).map(|i| i * stride).collect();
        cases::mix(&mut indices, seed);
        let start = indices[0];
        // A single cycle visits one word on every cache line before reuse.
        let mut data: Vec<_> = (0..bytes / size_of::<usize>()).collect();
        let mut previous = *indices.last().unwrap();
        for next in indices {
            data[previous] = next;
            previous = next;
        }
        Self {
            data,
            stride,
            start,
        }
    }

    fn count(&self, pattern: Access) -> usize {
        if pattern == Access::Stream {
            self.data.len()
        } else {
            self.data.len() / self.stride
        }
    }

    #[inline(never)]
    fn execute(&self, pattern: Access, laps: usize) -> usize {
        let mut sum = self.start;
        for _ in 0..laps {
            let data = black_box(&self.data[..]);
            match pattern {
                Access::Chase => {
                    for _ in 0..data.len() / self.stride {
                        sum = data[sum];
                    }
                }
                Access::Stream => sum = sum.wrapping_add(data.iter().copied().sum::<usize>()),
                Access::Strided => {
                    sum = sum.wrapping_add(data.iter().step_by(self.stride).copied().sum::<usize>())
                }
            }
        }
        black_box(sum)
    }
}

struct Team {
    ready: Barrier,
    completed: AtomicUsize,
    failed: AtomicBool,
    workers: usize,
}

impl Team {
    fn start(&self, cpu: &Cpu) -> bool {
        if let Err(e) = topology::pin(cpu.id) {
            eprintln!("CPU {}: {e}", cpu.id);
            self.failed.store(true, Ordering::Release);
        }
        self.ready.wait();
        !self.failed.load(Ordering::Acquire)
    }

    fn time(&self, walk: &Walk, pattern: Access, laps: usize) -> u128 {
        if self.ready.wait().is_leader() {
            self.completed.store(0, Ordering::Release);
        }
        self.ready.wait();
        let start = Instant::now();
        walk.execute(pattern, laps);
        let duration = start.elapsed().as_nanos();
        self.completed.fetch_add(1, Ordering::AcqRel);
        while self.completed.load(Ordering::Acquire) < self.workers {
            walk.execute(pattern, 1);
        }
        duration
    }

    fn measure(&self, cpu: &Cpu, repeats: u32) -> Vec<Row> {
        let mut rows = Vec::new();
        if !self.start(cpu) {
            return rows;
        }
        for bytes in cases::walks(self.workers) {
            let walk = Walk::new(bytes, cpu.line, 0x3141_u64 + cpu.id as u64);
            let mut patterns = [Access::Chase, Access::Stream, Access::Strided];
            cases::mix(&mut patterns, bytes as u64);
            for pattern in patterns {
                let count = walk.count(pattern);
                let minimum = if pattern == Access::Chase {
                    16384_usize
                } else {
                    131072
                };
                let laps = minimum.div_ceil(count);
                walk.execute(pattern, 1);
                for round in 1..=repeats {
                    let ns = self.time(&walk, pattern, laps);
                    rows.push(Row {
                        pattern,
                        bytes,
                        round,
                        ops: count * laps,
                        ns,
                    });
                }
            }
        }
        rows
    }
}

struct Row {
    pattern: Access,
    bytes: usize,
    round: u32,
    ops: usize,
    ns: u128,
}

pub(crate) fn capture(group: &[Cpu], repeats: u32, log: &mut impl Write) -> Result<()> {
    let ids = group
        .iter()
        .map(|c| c.id.to_string())
        .collect::<Vec<_>>()
        .join(",");
    let team = Team {
        ready: Barrier::new(group.len()),
        completed: AtomicUsize::new(0),
        failed: AtomicBool::new(false),
        workers: group.len(),
    };
    let samples = thread::scope(|scope| {
        let handles = group
            .iter()
            .map(|cpu| scope.spawn(|| team.measure(cpu, repeats)))
            .collect::<Vec<_>>();
        handles
            .into_iter()
            .map(|h| h.join().expect("cache worker"))
            .collect::<Vec<_>>()
    });
    if team.failed.load(Ordering::Acquire) {
        return Err("could not set thread affinity".into());
    }
    for (cpu, rows) in group.iter().zip(samples) {
        for r in rows {
            writeln!(
                log,
                "{}\t{}\t{}\t{}\t0\t{}\t{}\t{}",
                r.pattern.name(),
                cpu.id,
                ids,
                r.bytes,
                r.round,
                r.ops,
                r.ns
            )?;
        }
    }
    log.flush()?;
    println!("CPU memory measurements for {ids}");
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn dependent_chase_touches_every_line_once() {
        for line in [32, 64, 128] {
            let walk = Walk::new(8192, line, 73);
            let mut seen = vec![false; 8192 / line];
            let mut next = walk.start;
            for _ in 0..seen.len() {
                assert_eq!(next % walk.stride, 0);
                assert!(!seen[next / walk.stride]);
                seen[next / walk.stride] = true;
                next = walk.data[next];
            }
            assert_eq!(next, walk.start);
            assert_eq!(walk.execute(Access::Chase, 2), walk.start);
        }
    }
}
