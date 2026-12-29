// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Native clip, collected states, and reverse sweep tape.
use super::{A, Args, Blas, CudaDriver, CudaGraph, H, Modules, Plan, Pool, Ptr, Result, Rng, U};
use crate::carry::{floats, starts::upload};
use std::fs;

pub(super) struct Tape {
    pub n: u32,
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
        p.map_worlds("carry_table", 657, vec![A(self.ptr)])?;
        p.map_worlds("carry_initial", 657, vec![A(self.ptr)])?;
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
        let n = self.n;
        let starts = if mode == 1 { 4 * n } else { 2 * n };
        let mut draws = Vec::with_capacity(starts as usize * 4);
        for i in 0..starts {
            let v = if mode == 2 && i < n {
                rng.below(filled * n)
            } else {
                self.valid[rng.below(self.valid.len() as u32) as usize]
            };
            draws.extend(v.to_le_bytes());
        }
        driver.copy_bytes_h2d(self.draws, &draws)?;
        if (1..=2).contains(&mode) {
            let size = n * 29 * if mode == 1 { 3 } else { H };
            let samples: Vec<_> = (0..size).map(|_| 0.1 * rng.normal()).collect();
            driver.copy_h2d(self.noise, &samples)?;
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
