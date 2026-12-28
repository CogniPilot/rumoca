// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A complete window of held actions. The forward sweep saves physical inputs,
//! exogenous draws and credit assignments. Recompute the four-tick tape for each
//! reverse interval, bounding device memory independently of solver iteration count.
use super::{
    Batch, NU, Result, Rule,
    cycle::{Ports, verify_layout},
    interval::{Interval, Launch, Pool},
    objective::compare,
    replay::read,
};
use rumoca_exec_cuda::{CUdeviceptr as Ptr, CUmodule, CUstream, CudaDriver, CudaGraph};
use std::{ffi::OsString, path::Path};

const SNAP: usize = 304;
const DRAWS: usize = 104;
const PLAN: usize = 18;
const CREDIT: usize = 7;
const CRITIC: usize = 170;
const METRICS: usize = 5;
const CARRY: usize = 100;
const SENSOR: usize = 93;
const FRAMES: usize = 10;
const PELVIS: usize = 96;

struct Window<'d> {
    pool: Pool<'d>,
    interval: Interval<'d>,
    stages: Vec<Ports>,
    states: Ptr,
    reset: Ptr,
    actions: Ptr,
    draws: Ptr,
    timeline: Ptr,
    credit: Ptr,
    pending: Ptr,
    carry: Ptr,
    critic: Ptr,
    metrics: Ptr,
    error: Ptr,
    gradient: Ptr,
    hist: Ptr,
    pelvis: Ptr,
}

impl<'d> Window<'d> {
    fn new(
        driver: &'d CudaDriver,
        physics: CUmodule,
        task: CUmodule,
        n: usize,
        h: usize,
    ) -> Result<Self> {
        // The packed ABI uses 32-bit offsets. At these maxima every allocated
        // array, including the last checkpoint, fits in the address domain.
        if !(1..=8192).contains(&n) || !(1..=64).contains(&h) {
            return Err("window shape is out of range".into());
        }
        verify_layout(
            driver,
            task,
            "rmc_window_layout",
            &[
                1, SNAP, DRAWS, NU, PLAN, CREDIT, CRITIC, METRICS, CARRY, SENSOR, FRAMES, PELVIS,
            ],
        )?;
        let mut interval = Interval::new(driver, physics, n, 4)?;
        interval.bind_task(task)?;
        let first = *interval.task()?;
        let mut pool = Pool::new(driver, n);
        let mut stages = Vec::with_capacity(h);
        stages.push(first);
        for _ in 1..h {
            stages.push(first.checkpoint(&mut pool)?);
        }
        Ok(Self {
            states: pool.rows(4 * (h + 1) * SNAP)?,
            reset: pool.rows(4 * SNAP)?,
            actions: pool.rows(4 * h * NU)?,
            draws: pool.rows(4 * h * DRAWS)?,
            timeline: pool.rows(4 * PLAN)?,
            credit: pool.rows(4 * h * CREDIT)?,
            pending: pool.rows(4 * h * 2)?,
            carry: pool.rows(4 * CARRY)?,
            critic: pool.rows(4 * h * CRITIC)?,
            metrics: pool.rows(4 * h * METRICS)?,
            error: pool.rows(4)?,
            gradient: pool.rows(4 * h * NU)?,
            hist: pool.rows(4 * FRAMES * SENSOR)?,
            pelvis: pool.rows(4 * PELVIS * 2)?,
            stages,
            pool,
            interval,
        })
    }

    fn graph(&self) -> Result<CudaGraph<'_>> {
        let mut ops = Vec::new();
        let h = u32::try_from(self.stages.len())?;
        let n = u32::try_from(self.pool.worlds())?;
        let step = self.interval.frames.last().ok_or("missing physics step")?.z;
        let module = self.stages[0].module;
        for (index, p) in self.stages.iter().enumerate() {
            let t = u32::try_from(index)?;
            ops.push(Launch::indexed(
                module,
                "rmc_prepare_window",
                &[
                    self.states,
                    self.actions,
                    self.draws,
                    p.record,
                    p.warm,
                    p.context,
                    p.events,
                    self.timeline,
                    self.pending,
                    self.carry,
                    self.error,
                ],
                &[t, n],
            ));
            self.interval
                .append(&mut ops, Rule::Walking, Some(p), false)?;
            ops.push(Launch::indexed(
                module,
                "rmc_commit_window",
                &[
                    self.reset,
                    step,
                    p.values,
                    p.record,
                    p.context,
                    self.timeline,
                    self.interval.status,
                    self.states,
                    self.credit,
                    self.critic,
                    self.metrics,
                    self.error,
                ],
                &[t, h, n],
            ));
        }
        ops.push(Launch::indexed(
            module,
            "rmc_window_history",
            &[self.states, self.hist, self.pelvis, self.error],
            &[h, n],
        ));
        for (index, p) in self.stages.iter().enumerate().rev() {
            let t = u32::try_from(index)?;
            ops.push(Launch::indexed(
                module,
                "rmc_credit_window",
                &[self.credit, self.carry, p.cotangent, self.error],
                &[t, n],
            ));
            self.interval
                .append(&mut ops, Rule::Walking, Some(p), true)?;
            ops.push(Launch::indexed(
                module,
                "rmc_back_window",
                &[
                    p.gradient,
                    p.events,
                    self.interval.status,
                    p.status,
                    self.pending,
                    self.carry,
                    self.gradient,
                    self.error,
                ],
                &[t, n],
            ));
        }
        self.interval.capture(&ops)
    }

    fn load(&self, path: &Path) -> Result<()> {
        let h = self.stages.len();
        for (address, key, width) in [
            (self.states, "initial", SNAP),
            (self.reset, "restart", SNAP),
            (self.actions, "action", NU * h),
            (self.draws, "draws", DRAWS * h),
        ] {
            self.pool
                .driver()
                .copy_h2d(address, &read(path, key, width * self.pool.worlds())?)?;
        }
        Ok(())
    }

    fn launch(&self, graph: &CudaGraph<'_>) -> Result<()> {
        // SAFETY: The graph borrows the window. Its graph, allocations and
        // both checked modules are live until the synchronized status read.
        unsafe { graph.enqueue(CUstream::null())? };
        let mut flags = vec![255; 4 * self.pool.worlds()];
        self.pool.driver().copy_bytes_d2h(&mut flags, self.error)?;
        for (lane, word) in flags.as_chunks::<4>().0.iter().enumerate() {
            let rc = u32::from_le_bytes(*word);
            if rc != 0 {
                return Err(format!("window stage {rc} failed in world {lane}").into());
            }
        }
        Ok(())
    }

    fn fetch(&self, address: Ptr, width: usize) -> Result<Vec<f32>> {
        let mut out = vec![0.; width * self.pool.worlds()];
        self.pool.driver().copy_d2h(&mut out, address)?;
        Ok(out)
    }

    fn last(&self, start: Ptr, width: usize, step: usize) -> Result<Ptr> {
        let offset = 4 * width * step * self.pool.worlds();
        start
            .checked_add(u64::try_from(offset)?)
            .ok_or_else(|| "CUDA address overflow".into())
    }

    fn end_state(&self, dir: &Path, state: &[f32], metrics: &[f32]) -> Result<bool> {
        // Contact, integration, sensing and episode boundaries must agree exactly.
        // The gait clock and its sampled multipliers use transcendental functions.
        let reference = read(dir, "final", state.len())?;
        for (row, expected) in state
            .as_chunks::<SNAP>()
            .0
            .iter()
            .zip(reference.as_chunks::<SNAP>().0.iter())
        {
            Batch::same_bits(&row[..198], &expected[..198])?;
            Batch::same_bits(&row[207..], &expected[207..])?;
        }
        let expected = read(dir, "metrics", metrics.len())?;
        for (actual, reference) in metrics
            .as_chunks::<METRICS>()
            .0
            .iter()
            .zip(expected.as_chunks::<METRICS>().0.iter())
        {
            Batch::same_bits(&actual[1..3], &reference[1..3])?;
        }
        for (buffer, name, width) in [
            (self.hist, "hist", FRAMES * SENSOR),
            (self.pelvis, "pelvis", PELVIS * 2),
        ] {
            let actual = self.fetch(buffer, width)?;
            Batch::same_bits(&actual, &read(dir, name, actual.len())?)?;
        }
        println!("Matched final physical states, history and reset decisions bitwise");
        compare(
            dir,
            "final",
            state,
            SNAP,
            &[
                ("q", 36),
                ("v", 35),
                ("warm", 35),
                ("previous", NU),
                ("context", 72),
                ("timers", 4),
                ("sensors", 93),
            ],
        )
    }

    fn check(&self, dir: &Path) -> Result<()> {
        self.load(dir)?;
        let graph = self.graph()?;
        self.launch(&graph)?;
        let h = self.stages.len();
        let credit = self.fetch(self.last(self.credit, CREDIT, h - 1)?, CREDIT)?;
        let loss = credit
            .as_chunks::<CREDIT>()
            .0
            .iter()
            .map(|row| f64::from(row[6]))
            .sum::<f64>();
        let mut ok = compare(dir, "loss", &[loss as f32], 1, &[("negative_return", 1)])?;
        let metrics = self.fetch(self.metrics, h * METRICS)?;
        ok &= compare(
            dir,
            "metrics",
            &metrics,
            METRICS,
            &[
                ("reward", 1),
                ("term", 1),
                ("done", 1),
                ("value", 1),
                ("mirror", 1),
            ],
        )?;
        ok &= compare(
            dir,
            "critic",
            &self.fetch(self.critic, h * CRITIC)?,
            CRITIC,
            &[
                ("sensors", 93),
                ("goal", 8),
                ("root", 4),
                ("context", 63),
                ("stride", 2),
            ],
        )?;
        let final_state = self.fetch(self.last(self.states, SNAP, h)?, SNAP)?;
        ok &= self.end_state(dir, &final_state, &metrics)?;
        let gradient = self.fetch(self.gradient, h * NU)?;
        ok &= compare(dir, "gradient", &gradient, NU, &[("actions", NU)])?;
        self.launch(&graph)?;
        Batch::same_bits(&gradient, &self.fetch(self.gradient, h * NU)?)?;
        Batch::same_bits(&metrics, &self.fetch(self.metrics, h * METRICS)?)?;
        Batch::same_bits(
            &final_state,
            &self.fetch(self.last(self.states, SNAP, h)?, SNAP)?,
        )?;
        if !ok {
            return Err("trajectory or action gradient mismatch".into());
        }
        println!(
            "Matched return and action gradients, {} worlds × {h} held actions, loss {loss:.9}",
            self.pool.worlds()
        );
        Ok(())
    }
}

pub(crate) fn run(
    driver: &CudaDriver,
    task: CUmodule,
    mut args: impl Iterator<Item = OsString>,
) -> Result<()> {
    let physics = args.next().ok_or("missing physics module")?;
    let dir = args.next().ok_or("missing window reference")?;
    let n = args
        .next()
        .ok_or("missing worlds")?
        .to_string_lossy()
        .parse()?;
    let h = args
        .next()
        .ok_or("missing horizon")?
        .to_string_lossy()
        .parse()?;
    if args.next().is_some() {
        return Err("unexpected window argument".into());
    }
    let module = driver.load_cubin(Path::new(&physics))?;
    Window::new(driver, module, task, n, h)?.check(Path::new(&dir))
}
