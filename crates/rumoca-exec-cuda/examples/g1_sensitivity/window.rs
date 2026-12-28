// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A complete window of held actions or a state-feedback policy. The forward sweep saves physical inputs,
//! exogenous draws and credit assignments. Only decisions with a reserved
//! checkpoint retain physics state across the two sweeps.
mod policy;
mod saved;
mod update;
use super::{
    Batch, NU, Result, Rule,
    cycle::{Ports, layout_version, verify_layout},
    interval::Sweep,
    objective::compare,
    replay::read,
};
use crate::actor_regression::{graph::Plan, rollout::schedule::Schedule};
use crate::g1_plant::{Interval, Launch, Pool, checkpoint::Checkpoint};
use policy::Policy;
use rumoca_exec_cuda::{CUdeviceptr as Ptr, CUmodule, CUstream, CudaDriver, CudaGraph};
use std::{ffi::OsString, path::Path};
use update::{Learner, live};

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

#[derive(Clone, Copy, PartialEq)]
enum Pass {
    Frozen,
    Collect,
    Learn,
}

struct Window<'d> {
    pool: Pool<'d>,
    replay_layout: live::ReplayLayout,
    interval: Interval<'d>,
    stages: Vec<Ports>,
    replay_slot: Option<Checkpoint>,
    update_forecast: Option<saved::validation::Forecast>,
    policy: Option<Policy>,
    learner: Option<Learner>,
    pre: Ptr,
    restart_obs: Ptr,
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
        let layout = [
            SNAP, DRAWS, NU, PLAN, CREDIT, CRITIC, METRICS, CARRY, SENSOR, FRAMES, PELVIS,
        ];
        let version = layout_version(driver, task, "rmc_window_layout", &layout)?;
        let replay_layout = live::ReplayLayout::from_version(version)?;
        let mut interval = Interval::new(driver, physics, n, 4)?;
        let first = interval.bind_task(task)?;
        let mut pool = Pool::new(driver, n);
        let mut stages = Vec::with_capacity(h);
        stages.push(first);
        for _ in 1..h {
            stages.push(first.checkpoint(&mut pool)?);
        }
        Ok(Self {
            replay_layout,
            replay_slot: None,
            update_forecast: None,
            policy: None,
            learner: None,
            pre: pool.rows(4 * (h + 1) * CRITIC)?,
            restart_obs: pool.rows(4 * CRITIC)?,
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

    fn graph(&self, pass: Pass) -> Result<CudaGraph<'_>> {
        let mut ops = Vec::new();
        let h = if pass == Pass::Collect {
            1
        } else {
            u32::try_from(self.stages.len())?
        };
        let n = u32::try_from(self.pool.worlds())?;
        let module = self.stages[0].module;
        let mut plan = Plan::new(
            self.pool.driver(),
            self.policy.as_ref().map_or(module, |p| p.fit),
        );
        ops.push(Launch::task(
            module,
            "rmc_init_window",
            &[
                if pass == Pass::Frozen {
                    self.states
                } else {
                    self.reset
                },
                self.reset,
                // Replay already supplied the pre-state observation, including stride speed.
                if pass == Pass::Frozen {
                    self.pre
                } else {
                    self.critic
                },
                self.restart_obs,
                self.error,
            ],
            n,
        ));
        if let Some(policy) = &self.policy {
            self.interval.drain(&mut ops, &mut plan)?;
            policy.begin(&mut plan, self)?;
        }
        self.forward(&mut ops, &mut plan, n, h, pass)?;
        if pass == Pass::Frozen {
            ops.push(Launch::indexed(
                module,
                "rmc_window_history",
                &[self.states, self.hist, self.pelvis, self.error],
                &[h, n],
            ));
        }
        if pass != Pass::Collect {
            self.backward(&mut ops, &mut plan, n, pass)?;
        }
        if let Some(policy) = &self.policy {
            self.interval.drain(&mut ops, &mut plan)?;
            plan.capture(&policy.blas)
        } else {
            self.interval.capture(&ops)
        }
    }

    fn forward(
        &self,
        ops: &mut Vec<Launch>,
        plan: &mut Plan<'_>,
        n: u32,
        h: u32,
        pass: Pass,
    ) -> Result<()> {
        let step = self.interval.frames.last().ok_or("missing physics step")?.z;
        let module = self.stages[0].module;
        for (index, p) in self.stages.iter().take(h as usize).enumerate() {
            let t = u32::try_from(index)?;
            if let Some(policy) = &self.policy {
                self.interval.drain(ops, plan)?;
                policy.act(plan, self, index, n, pass, false)?;
            }
            let ports = [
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
                if pass == Pass::Frozen { 0 } else { self.pelvis },
            ];
            ops.push(Launch::indexed(
                module,
                "rmc_prepare_window",
                &ports,
                &[t, n],
            ));
            self.interval
                .append(ops, Rule::Walking, Some(p), Sweep::Forward)?;
            let value = self.policy.as_ref().filter(|_| pass != Pass::Collect);
            let boundary = if let Some(policy) = value {
                self.interval.drain(ops, plan)?;
                policy.value(plan, p.values, n, t + 1 == h)?
            } else {
                0
            };
            ops.push(Launch::indexed(
                module,
                "rmc_commit_window",
                &[
                    self.reset,
                    p.saved.map_or(step, |c| c.output),
                    p.values,
                    p.record,
                    p.context,
                    self.timeline,
                    p.saved.map_or(self.interval.status, |c| c.status),
                    self.states,
                    self.credit,
                    self.critic,
                    self.metrics,
                    self.error,
                    self.restart_obs,
                    self.pre,
                    value.map_or(0, |p| p.value),
                    value.map_or(0, |p| p.restart_value),
                    boundary,
                ],
                &[t, h, n],
            ));
        }
        Ok(())
    }

    fn rebuild_actions(&self) -> bool {
        self.policy
            .as_ref()
            .is_some_and(|p| p.actor.replay_changes_inputs())
    }

    fn backward(
        &self,
        ops: &mut Vec<Launch>,
        plan: &mut Plan<'_>,
        n: u32,
        pass: Pass,
    ) -> Result<()> {
        let module = self.stages[0].module;
        let sweep = if self.rebuild_actions() {
            Sweep::Rebuild
        } else {
            Sweep::Reverse
        };
        for (index, mut p) in self.stages.iter().copied().enumerate().rev() {
            let t = u32::try_from(index)?;
            if let Some(policy) = &self.policy {
                self.interval.drain(ops, plan)?;
                policy.bootstrap(plan, self, index, n, pass)?;
            }
            if sweep == Sweep::Rebuild {
                p.saved = self.replay_slot;
            }
            ops.push(Launch::indexed(
                module,
                "rmc_credit_window",
                &[
                    self.credit,
                    self.carry,
                    p.cotangent,
                    self.error,
                    self.policy.as_ref().map_or(0, |p| p.critic_bar),
                    self.policy.as_ref().map_or(0, |p| p.sensor_bar),
                ],
                &[t, n],
            ));
            self.interval.append(ops, Rule::Walking, Some(&p), sweep)?;
            ops.push(Launch::indexed(
                module,
                "rmc_back_window",
                &[
                    p.gradient,
                    p.events,
                    p.saved.map_or(self.interval.status, |c| c.status),
                    p.status,
                    self.pending,
                    self.carry,
                    self.gradient,
                    self.error,
                ],
                &[t, n],
            ));
            if let Some(policy) = &self.policy {
                self.interval.drain(ops, plan)?;
                policy.back(plan, self, index, n, pass)?;
            }
        }
        Ok(())
    }

    fn load(&self, path: &Path) -> Result<()> {
        let h = self.stages.len();
        if self.policy.is_none() {
            self.pool.driver().copy_h2d(
                self.actions,
                &read(path, "action", h * NU * self.pool.worlds())?,
            )?;
        }
        for (address, key, width) in [
            (self.states, "initial", SNAP),
            (self.reset, "restart", SNAP),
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
        self.status()
    }

    fn status(&self) -> Result<()> {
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

    fn actor_loss(&self) -> Result<f64> {
        let credit = self.fetch(
            self.last(self.credit, CREDIT, self.stages.len() - 1)?,
            CREDIT,
        )?;
        let loss = credit
            .as_chunks::<CREDIT>()
            .0
            .iter()
            .map(|row| f64::from(row[6]))
            .sum::<f64>();
        if !loss.is_finite() {
            return Err("nonfinite negative return".into());
        }
        Ok(loss)
    }

    fn check(&self, dir: &Path, graph: &CudaGraph<'_>) -> Result<()> {
        self.load(dir)?;
        self.launch(graph)?;
        let h = self.stages.len();
        let loss = self.actor_loss()?;
        let mut ok = compare(dir, "loss", &[loss as f32], 1, &[("negative_return", 1)])?;
        if let Some(policy) = &self.policy {
            ok &= policy.check(self, dir)?;
        }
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
        let gradient = self.fetch(self.gradient, h * NU)?;
        ok &= compare(dir, "gradient", &gradient, NU, &[("actions", NU)])?;
        ok &= self.end_state(dir, &final_state, &metrics)?;
        self.launch(graph)?;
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
    let mut args = args.peekable();
    let (checkpoints, mut recording) = saved::Request::read(&mut args)?;
    if let Some(trial) = &mut recording {
        trial.observe_memory(driver)?;
    }
    let module = driver.load_cubin(Path::new(&physics))?;
    let mut w = Window::new(driver, module, task, n, h)?;
    let dir = Path::new(&dir);
    let mut repeats = 0u32;
    if let Some(fit) = args.next() {
        let target = args.next().ok_or("missing target module")?;
        let library = args.next().ok_or("missing BLAS library")?;
        let table = args.next().ok_or("missing policy deployment")?;
        let deployment = Schedule::read(Path::new(&table))?;
        let policy = Policy::new(
            &mut w.pool,
            h,
            dir,
            driver.load_cubin(Path::new(&fit))?,
            driver.load_cubin(Path::new(&target))?,
            Path::new(&library),
            &deployment,
        )?;
        w.policy = Some(policy);
        if let Some(flag) = args.next() {
            if flag != "--update" {
                return Err("expected --update".into());
            }
            repeats = args
                .next()
                .ok_or("missing repeat count")?
                .to_string_lossy()
                .parse()?;
            if repeats > 1000 {
                return Err("too many timing samples".into());
            }
            w.learner = Some(Learner::new(&mut w, dir, Path::new(&library), &deployment)?);
        }
    }
    checkpoints.bind(&mut w)?;
    let live = live::Request::read(args)?;
    let graph = w.graph(Pass::Frozen)?;
    w.check(dir, &graph)?;
    if let Some(trial) = &mut recording {
        trial.observe_memory(driver)?;
    }
    if let Some(ref learner) = w.learner {
        learner.run(&w, dir, &graph, repeats)?;
    }
    if let Some(live) = live {
        drop(graph);
        live.run(&mut w, recording)?;
    }
    Ok(())
}
