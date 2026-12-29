// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Native clip, collected states, and reverse sweep tape.
use super::{
    A, Args, Blas, CudaDriver, CudaGraph, H, Modules, Plan, Pool, Ptr, Result, Rng, Session, U,
    rollout::Rollout,
};
use crate::carry::{floats, starts::upload};
use std::fs;

pub(super) struct Tape {
    pub n: u32,
    pub task_block: u32,
    pub capacity: u32,
    pub ptr: Ptr,
    pub scale: Ptr,
    pub history: Ptr,
    pub goal: Ptr,
    pub pre: Ptr,
    pub post: Ptr,
    pub action: Ptr,
    pub gradient: Ptr,
    pub metrics: Ptr,
    pub error: Ptr,
    pub cache: Ptr,
    pub states: Ptr,
    pub clock: Ptr,
    valid: Vec<u32>,
    draws: Ptr,
    noise: Ptr,
}

impl Tape {
    pub(super) fn new(pool: &mut Pool<'_>, args: &Args) -> Result<Self> {
        let n = args.worlds;
        let capacity = (1 + (5 * args.updates) / 2).min(1000);
        let mask = fs::read(args.task.join("valid.u8"))?;
        let valid: Vec<_> = mask
            .iter()
            .enumerate()
            .filter(|(_, ok)| **ok == 1)
            .map(|(i, _)| i as u32)
            .collect();
        if mask.len() != 657
            || valid.is_empty()
            || mask.iter().any(|x| *x > 1)
            || mask[655..] != [0, 0]
        {
            return Err("invalid start mask".into());
        }
        let mut table = |name, width: usize| upload(pool, &floats(&args.task, name, 657 * width)?);
        let motion = table("motion.f32", 84)?;
        let labels = table("labels.f32", 11)?;
        let goals = table("goal.f32", 68)?;
        let links = pool.bytes(4 * 657 * 390)?;
        let scale = pool.bytes(4 * 29)?;
        let states = pool.rows(4 * 1101 * (H + 1) as usize)?;
        let replay = pool.rows(4 * 1101 * capacity as usize)?;
        let commands = pool.rows(4 * 87 * H as usize)?;
        let bar = pool.rows(4 * 1121)?;
        let mut slab = |bytes: usize| pool.rows(bytes * H as usize);
        let pre = slab(4 * 918)?;
        let post = slab(4 * 918)?;
        let action = slab(4 * 29)?;
        let metrics = slab(4 * 8)?;
        let gradient = slab(4 * 29)?;
        let noise = slab(4 * 29)?;
        let history = slab(2 * 957)?;
        let goal = slab(2 * 786)?;
        let draws = pool.rows(4 * 4)?;
        let clock = pool.bytes(12)?;
        let error = pool.bytes(4)?;
        pool.driver().copy_bytes_h2d(error, &[0; 4])?;
        let initial = pool.bytes(4 * 918 * 657)?;
        let cache = pool.rows(4 * 509 * H as usize)?;
        let fields = [
            motion, labels, goals, links, scale, states, replay, commands, bar, pre, post, action,
            metrics, gradient, noise, history, goal, draws, clock, error, initial, cache,
        ];
        let ptr = pool.bytes(22 * 8)?;
        pool.driver()
            .copy_bytes_h2d(ptr, fields.map(u64::to_le_bytes).as_flattened())?;
        Ok(Self {
            n,
            task_block: args.task_worlds_per_block,
            cache,
            states,
            clock,
            capacity,
            ptr,
            scale,
            history,
            goal,
            pre,
            post,
            action,
            gradient,
            metrics,
            error,
            valid,
            draws,
            noise,
        })
    }

    pub(super) fn init<'d>(
        &self,
        driver: &'d CudaDriver,
        m: Modules,
        blas: &Blas,
    ) -> Result<CudaGraph<'d>> {
        let mut p = Plan::new(driver, m.task);
        p.map_worlds("carry_table", 657, self.task_block, vec![A(self.ptr)])?;
        p.map_worlds("carry_initial", 657, self.task_block, vec![A(self.ptr)])?;
        p.capture(blas)
    }

    pub(super) fn begin(
        &self,
        driver: &CudaDriver,
        m: Modules,
        mode: u32,
        slot: u32,
        filled: u32,
        rng: &mut Rng,
    ) -> Result<()> {
        let draws = Draws::new(self.n, &self.valid, mode, filled, rng);
        self.submit(driver, m, slot, draws)
    }

    pub(super) fn window(&self, it: u32, prefetch: bool, rng: &mut Rng) -> Window {
        Window::new(self.n, &self.valid, self.capacity, it, prefetch, rng)
    }

    fn submit(&self, driver: &CudaDriver, m: Modules, slot: u32, draws: Draws) -> Result<()> {
        let n = self.n;
        let mode = draws.mode;
        driver.copy_bytes_h2d(self.draws, draws.indices.as_flattened())?;
        if !draws.noise.is_empty() {
            driver.copy_h2d(self.noise, &draws.noise)?;
        }
        let kernel = driver.get_function(m.task, "carry_begin")?;
        // SAFETY: draws refer to populated replay rows or pre-screened starts.
        // The driver takes a snapshot of scalar parameters. Tape storage lives through synchronization.
        unsafe {
            driver.enqueue_arguments(
                kernel,
                [n.div_ceil(128), 1, 1],
                [128, 1, 1],
                rumoca_exec_cuda::CUstream::null(),
                &[A(self.ptr), U(n), U(mode), U(slot)],
                "carry_begin",
            )?;
        }
        Ok(())
    }
}

// Only the indices and independent exploration noise can move across an update.
// The device still reads replay states after collection, on the original stream.
struct Draws {
    mode: u32,
    indices: Vec<[u8; 4]>,
    noise: Vec<f32>,
}

impl Draws {
    fn new(n: u32, valid: &[u32], mode: u32, filled: u32, rng: &mut Rng) -> Self {
        let starts = if mode == 1 { 4 * n } else { 2 * n };
        let indices = (0..starts)
            .map(|i| {
                let row = if mode == 2 && i < n {
                    rng.below(filled * n)
                } else {
                    valid[rng.below(valid.len() as u32) as usize]
                };
                row.to_le_bytes()
            })
            .collect();
        let ticks = match mode {
            1 => 3,
            2 => H,
            _ => 0,
        };
        let noise = (0..n * 29 * ticks).map(|_| 0.1 * rng.normal()).collect();
        Self {
            mode,
            indices,
            noise,
        }
    }
}

pub(super) struct Window {
    start: u32,
    end: u32,
    steps: u32,
    filled: u32,
    collector: Draws,
    learner: Option<Draws>,
}

impl Window {
    fn new(n: u32, valid: &[u32], capacity: u32, it: u32, prefetch: bool, rng: &mut Rng) -> Self {
        // Alternating 2 and 3 collector steps, with one populated slot at initialization.
        let before = 5 * it / 2;
        let after = 5 * (it + 1) / 2;
        let filled = (1 + after).min(capacity);
        let collector = Draws::new(n, valid, 1, 0, rng);
        let learner = prefetch.then(|| Draws::new(n, valid, 2, filled, rng));
        Self {
            start: before % capacity,
            end: after % capacity,
            steps: after - before,
            filled,
            collector,
            learner,
        }
    }

    pub(super) fn forward(
        self,
        session: &Session<'_, '_>,
        rollout: &Rollout<'_>,
        rng: &mut Rng,
    ) -> Result<()> {
        let t = session.t;
        t.submit(session.driver, session.m, self.start, self.collector)?;
        rollout.forward(self.steps, false)?;
        let learner = self
            .learner
            .unwrap_or_else(|| Draws::new(t.n, &t.valid, 2, self.filled, rng));
        t.submit(session.driver, session.m, self.end, learner)?;
        rollout.forward(H, false)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn scheduled_draws_match_incremental_replay_through_wraparound() {
        let valid = [2, 5, 13, 21];
        for (capacity, updates) in [(3, 1), (8, 5), (1000, 600)] {
            let mut serial = Rng {
                state: 42,
                spare: None,
            };
            let mut ahead = Rng {
                state: 42,
                spare: None,
            };
            let mut slot = 0;
            let mut filled = 1;
            for it in 0..updates {
                let window = Window::new(3, &valid, capacity, it, true, &mut ahead);
                let k = 2 + it % 2;
                assert_eq!((window.start, window.steps), (slot, k));
                let c = Draws::new(3, &valid, 1, filled, &mut serial);
                slot = (slot + k) % capacity;
                filled = capacity.min(filled + k);
                assert_eq!((window.end, window.filled), (slot, filled));
                let l = Draws::new(3, &valid, 2, filled, &mut serial);
                for (prefetched, expected) in [(window.collector, c), (window.learner.unwrap(), l)]
                {
                    assert_eq!(prefetched.indices, expected.indices);
                    assert_eq!(prefetched.noise, expected.noise);
                }
                // Intervening optimizer samples also see the same random sequence.
                assert_eq!(serial.next(), ahead.next());
                assert_eq!(serial.spare, ahead.spare);
            }
        }
    }
}
