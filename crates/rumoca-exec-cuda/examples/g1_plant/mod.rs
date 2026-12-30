// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Kernel schedule for a held command. A reverse sweep reads either the
//! caller's checkpoint or the per-tick solver state retained by full replay.
//! Both visit ticks in reverse order. A checkpoint may retain the seed
//! across several ticks inside one warp.
pub(crate) mod checkpoint;
mod pullback;
mod shape;

use checkpoint::Checkpoint;
use pullback::Span;
use rumoca_exec_cuda::{
    CUdeviceptr as Ptr, CUfunction, CUmodule, CudaDriver, CudaGraph, CudaKernelArgument as Arg,
    CudaKernelStage,
};
pub(crate) use shape::Scene;

use std::{cell::RefCell, error::Error};

pub(crate) type Result<T> = std::result::Result<T, Box<dyn Error>>;
pub(crate) const NQ: usize = Scene::ROBOT.position();
pub(crate) const NV: usize = Scene::ROBOT.velocity();
pub(crate) const NU: usize = 29;
pub(crate) const BODY_ROWS: usize = NU + 2;
pub(crate) const OBSERVATION: usize = Scene::ROBOT.observation();
pub(crate) const STATE: usize = NQ + NV;
pub(crate) const DIFF: usize = Scene::ROBOT.gradient();
pub(crate) const INPUT: usize = Scene::ROBOT.input();
pub(crate) const OUTPUT: usize = Scene::ROBOT.output();

#[derive(Clone, Copy)]
pub(crate) enum Rule {
    Exact,
    Walking,
}

struct Layout {
    dual: usize,
    exchange: usize,
    pullback: pullback::Plan,
}

impl Layout {
    fn load(
        driver: &CudaDriver,
        module: CUmodule,
        scene: Scene,
        worlds: usize,
        ticks: usize,
    ) -> Result<Self> {
        let (address, len) = driver.module_global(module, &scene.symbol("interval_layout"))?;
        if !len.is_multiple_of(4) || !(10..=10 + 3 * pullback::MAX_ROWS).contains(&(len / 4)) {
            return Err("invalid sensitivity layout header".into());
        }
        let mut raw = vec![0; len];
        driver.copy_bytes_d2h(&mut raw, address)?;
        let words: Vec<_> = raw
            .as_chunks::<4>()
            .0
            .iter()
            .map(|&bytes| u32::from_le_bytes(bytes) as usize)
            .collect();
        if words[..6]
            != [
                4,
                scene.input() * 4,
                scene.output() * 4,
                scene.state() * 4,
                scene.gradient() * 4,
                scene.observation() * 4,
            ]
            || words[6..8]
                .iter()
                .any(|s| !(4..=1 << 22).contains(s) || !s.is_multiple_of(4))
        {
            return Err(format!("incompatible interval layout {words:?}").into());
        }
        let present = |name| driver.has_function(module, &scene.symbol(name));
        let kernels = pullback::Kernels::checked(
            present("saved_dual")?,
            present("saved_gradient")?,
            present("saved_pullback")?,
        )?;
        Ok(Self {
            dual: words[6],
            exchange: words[7],
            pullback: pullback::plan(&words[8..], worlds, ticks, kernels)?,
        })
    }
}

pub(crate) struct Pool<'d> {
    driver: &'d CudaDriver,
    n: usize,
    allocations: Vec<Ptr>,
    mapped: Vec<rumoca_exec_cuda::MappedBytes<'d>>,
}

impl<'d> Pool<'d> {
    pub(crate) fn new(driver: &'d CudaDriver, n: usize) -> Self {
        Self {
            driver,
            n,
            allocations: Vec::new(),
            mapped: Vec::new(),
        }
    }

    pub(crate) fn driver(&self) -> &CudaDriver {
        self.driver
    }
    pub(crate) fn worlds(&self) -> usize {
        self.n
    }
    pub(crate) fn rows(&mut self, width: usize) -> Result<Ptr> {
        let len = width
            .checked_mul(self.n)
            .ok_or("interval buffer overflow")?;
        self.bytes(len)
    }
    pub(crate) fn bytes(&mut self, len: usize) -> Result<Ptr> {
        self.allocate_bytes(len, false)
    }

    pub(crate) fn allocate_bytes(&mut self, len: usize, map_host: bool) -> Result<Ptr> {
        if map_host {
            let size = std::num::NonZeroUsize::new(len).ok_or("empty host mapping")?;
            let owner = self.driver.mapped_bytes(size)?;
            let ptr = owner.device_ptr();
            self.mapped.push(owner);
            return Ok(ptr);
        }
        let ptr = self.driver.alloc_bytes(len)?;
        self.allocations.push(ptr);
        Ok(ptr)
    }
}

impl Drop for Pool<'_> {
    fn drop(&mut self) {
        self.mapped.clear();
        for ptr in self.allocations.drain(..) {
            let _ = self.driver.free(ptr);
        }
    }
}

#[derive(Clone, Copy)]
pub(crate) struct Frame {
    pub(crate) x: Ptr,
    pub(crate) z: Ptr,
    pub(crate) gradient: Ptr,
}

#[derive(Clone, Copy)]
pub(crate) struct Observation {
    pub(crate) value: Ptr,
    pub(crate) cotangent: Ptr,
    pub(crate) combined: Ptr,
}

pub(crate) struct Interval<'d> {
    pub(crate) pool: Pool<'d>,
    module: CUmodule,
    scene: Scene,
    pub(crate) frames: Vec<Frame>,
    pub(crate) seed: Ptr,
    pub(crate) tail: Ptr,
    pub(crate) observation: Option<Observation>,
    pub(crate) status: Ptr,
    dual: Ptr,
    exchange_bytes: usize,
    pullback: pullback::Plan,
    joined_shared_bytes: u32,
    exchanges: RefCell<Pool<'d>>,
}

pub(crate) struct Launch {
    pub(crate) task: Option<CUmodule>,
    name: &'static str,
    pub(crate) args: Vec<Arg>,
    pub(crate) shared_bytes: u32,
}

impl Launch {
    pub(crate) fn new(name: &'static str, addresses: &[Ptr]) -> Self {
        Self {
            task: None,
            shared_bytes: 0,
            name,
            args: addresses.iter().copied().map(Arg::Address).collect(),
        }
    }
}

impl<'d> Interval<'d> {
    pub(crate) fn new(
        driver: &'d CudaDriver,
        module: CUmodule,
        n: usize,
        ticks: usize,
    ) -> Result<Self> {
        Self::for_scene(driver, module, Scene::ROBOT, n, ticks)
    }

    pub(crate) fn for_scene(
        driver: &'d CudaDriver,
        module: CUmodule,
        scene: Scene,
        n: usize,
        ticks: usize,
    ) -> Result<Self> {
        if !(1..=1 << 20).contains(&n) || !(1..=1024).contains(&ticks) {
            return Err("invalid interval shape".into());
        }
        let layout = Layout::load(driver, module, scene, n, ticks)?;
        let mut pool = Pool::new(driver, n);
        let seed = pool.rows(4 * scene.state())?;
        let status = pool.rows(4)?;
        let dual = pool.rows(layout.dual)?;
        let mut frames = Vec::with_capacity(ticks);
        for _ in 0..ticks {
            frames.push(Frame {
                x: pool.rows(4 * scene.input())?,
                z: pool.rows(4 * scene.output())?,
                gradient: pool.rows(4 * scene.gradient())?,
            });
        }
        Ok(Self {
            pool,
            module,
            scene,
            frames,
            seed,
            observation: None,
            tail: 0,
            status,
            dual,
            exchange_bytes: layout.exchange,
            pullback: layout.pullback,
            joined_shared_bytes: 0,
            exchanges: RefCell::new(Pool::new(driver, n)),
        })
    }

    pub(crate) fn with_motion(&mut self) -> Result<Ptr> {
        let cotangent = self.pool.rows(4 * self.scene.observation())?;
        self.observation = Some(Observation {
            value: self.pool.rows(4 * self.scene.observation())?,
            cotangent,
            combined: self.pool.rows(4 * self.scene.state())?,
        });
        Ok(cotangent)
    }

    // Allocate while planning, never during graph replay. A recorded step
    // publishes its active set before the next assembly. Only a pullback
    // reading live solver state requires all tick workspaces to coexist.
    fn exchange(&self, tick: usize, checkpoint: Option<Ptr>) -> Result<Ptr> {
        let slot = if checkpoint.is_some() { 0 } else { tick };
        let mut pool = self.exchanges.borrow_mut();
        while pool.allocations.len() <= slot {
            pool.rows(self.exchange_bytes)?;
        }
        Ok(pool.allocations[slot])
    }

    // Intermediate primal and gradient storage is shared. The first input
    // and last output must survive until their own decision's reverse pass.
    fn frame(&self, tick: usize, checkpoint: Option<Checkpoint>) -> Frame {
        let mut frame = self.frames[tick];
        if let Some(c) = checkpoint {
            if tick == 0 {
                frame.x = c.input;
            }
            if tick + 1 == self.frames.len() {
                frame.z = c.output;
            }
        }
        frame
    }

    pub(crate) fn append_step(
        &self,
        launches: &mut Vec<Launch>,
        rule: Rule,
        reset_errors: bool,
        checkpoint: Option<Checkpoint>,
    ) -> Result<()> {
        self.append_step_with_loads(launches, rule, reset_errors, checkpoint, None)
    }

    pub(crate) fn append_step_with_loads(
        &self,
        launches: &mut Vec<Launch>,
        rule: Rule,
        reset_errors: bool,
        checkpoint: Option<Checkpoint>,
        box_loads: Option<Ptr>,
    ) -> Result<()> {
        let status = checkpoint.map_or(self.status, |c| c.status);
        let observation = checkpoint.and_then(|c| c.observation).or(self.observation);
        for i in 0..self.frames.len() {
            let Frame { x, z, .. } = self.frame(i, checkpoint);
            let system = self.exchange(i, checkpoint.map(|c| c.slot))?;
            let next = self.frames.get(i + 1).map_or(0, |f| f.x);
            let mut assemble = Launch::new("system", &[x, system, status]);
            // A caller may keep failed worlds invalid across multiple submissions.
            assemble
                .args
                .push(Arg::Unsigned(u32::from(i != 0 || !reset_errors)));
            assemble
                .args
                .push(Arg::Unsigned(u32::from(matches!(rule, Rule::Walking))));
            launches.push(assemble);
            let args = [x, system, z, status, next];
            if let Some(Checkpoint { slot, .. }) = checkpoint {
                let mut record = Launch::new("record", &args);
                record.args.push(Arg::Address(slot));
                record.args.push(Arg::Unsigned(i as u32));
                launches.push(record);
            } else {
                launches.push(Launch::new("step", &args));
            }
        }
        if let Some(o) = observation {
            let frame = self.frame(self.frames.len() - 1, checkpoint);
            launches.push(Launch::new("observe", &[frame.x, frame.z, o.value, status]));
        }
        if let Some(rows) = box_loads {
            self.append_box_loads(launches, rows, checkpoint)?;
        }
        Ok(())
    }

    /// Export the active contact rows while the last substep is still live.
    fn append_box_loads(
        &self,
        launches: &mut Vec<Launch>,
        rows: Ptr,
        checkpoint: Option<Checkpoint>,
    ) -> Result<()> {
        if self.scene.roots() != 2 {
            return Err("box contacts require a free payload".into());
        }
        let end = self.exchange(self.frames.len() - 1, checkpoint.map(|c| c.slot))?;
        let status = checkpoint.map_or(self.status, |c| c.status);
        launches.push(Launch::new("box_loads", &[end, rows, status]));
        Ok(())
    }

    pub(crate) fn append_pullback(
        &self,
        launches: &mut Vec<Launch>,
        rule: Rule,
        checkpoint: Option<Checkpoint>,
    ) -> Result<()> {
        let initial = self.frame(0, checkpoint).x;
        let status = checkpoint.map_or(self.status, |c| c.status);
        let observation = checkpoint.and_then(|c| c.observation).or(self.observation);
        let checkpoint = checkpoint.map(|c| c.slot);
        let mut seed = self.seed;
        if let Some(o) = observation {
            let last = self.frames.len() - 1;
            let frame = &self.frames[last];
            let (name, x, z) = match checkpoint {
                Some(slot) => ("saved_observe_reverse", initial, slot),
                None => ("observe_reverse", frame.x, frame.z),
            };
            let mut observe = Launch::new(name, &[x, z, o.cotangent, seed, o.combined, status]);
            if checkpoint.is_some() {
                observe.args.push(Arg::Unsigned(last as u32));
            }
            launches.push(observe);
            seed = o.combined;
        }
        let mut tail = self.tail;
        // Full replay exposes each tick's solver state and stays separate.
        let replay;
        let spans = if checkpoint.is_some() {
            &self.pullback.spans
        } else {
            replay = (0..self.frames.len()).rev().map(Span::Split).collect();
            &replay
        };
        let walking = u32::from(matches!(rule, Rule::Walking));
        for &span in spans {
            let tick = match span {
                Span::Joined { begin, end } => {
                    let slot = checkpoint.ok_or("joined pullback requires a checkpoint")?;
                    let output = self.frames[begin].gradient;
                    let mut fused =
                        Launch::new("saved_pullback", &[initial, slot, seed, output, status]);
                    fused.shared_bytes = self.joined_shared_bytes;
                    fused.args.extend([
                        Arg::Unsigned(walking),
                        Arg::Address(tail),
                        Arg::Unsigned(begin as u32),
                        Arg::Unsigned(end as u32),
                    ]);
                    launches.push(fused);
                    tail = output;
                    continue;
                }
                Span::Split(tick) => tick,
            };
            let frame = self.frames[tick];
            let (mut dual, mut vjp) = match checkpoint {
                Some(slot) => (
                    Launch::new("saved_dual", &[initial, slot]),
                    Launch::new("saved_gradient", &[initial, slot]),
                ),
                None => {
                    let live = [frame.x, self.exchange(tick, None)?, frame.z];
                    (Launch::new("dual", &live), Launch::new("gradient", &live))
                }
            };
            let outputs = [self.dual, frame.gradient, status].map(Arg::Address);
            dual.args.push(Arg::Address(seed));
            dual.args.extend_from_slice(&outputs);
            dual.args.push(Arg::Address(tail));
            vjp.args.extend(outputs);
            vjp.args.push(Arg::Unsigned(walking));
            vjp.args.push(Arg::Address(tail));
            if checkpoint.is_some() {
                dual.args.push(Arg::Unsigned(tick as u32));
                vjp.args.push(Arg::Unsigned(tick as u32));
            }
            launches.extend([dual, vjp]);
            tail = frame.gradient;
        }
        Ok(())
    }

    pub(crate) fn resolve(&self, op: &Launch) -> Result<(CUfunction, u32)> {
        let driver = self.pool.driver();
        let rows = u32::try_from(self.pool.worlds())?;
        let (function, blocks) = match op.task {
            Some(module) => (driver.get_function(module, op.name)?, rows.div_ceil(32)),
            None => (
                driver.get_function(self.module, &self.scene.symbol(op.name))?,
                rows,
            ),
        };
        Ok((function, blocks))
    }

    pub(crate) fn with_stages<T>(
        &self,
        launches: &[Launch],
        build: impl FnOnce(&[CudaKernelStage<'_>]) -> Result<T>,
    ) -> Result<T> {
        let order: Vec<_> = (0..launches.len()).collect();
        let mut stages = Vec::with_capacity(launches.len());
        for (i, op) in launches.iter().enumerate() {
            let (function, blocks) = self.resolve(op)?;
            stages.push(CudaKernelStage {
                function,
                grid: [blocks, 1, 1],
                block: [32, 1, 1],
                shared_bytes: op.shared_bytes,
                arguments: &op.args,
                predecessors: &order[i.saturating_sub(1)..i],
            });
        }
        build(&stages)
    }

    pub(crate) fn capture(&self, launches: &[Launch]) -> Result<CudaGraph<'_>> {
        self.with_stages(launches, |stages| {
            // SAFETY: the layout was checked before allocation. Physics uses one warp per world
            // and task arithmetic uses one thread per world.
            // All dependent stages are ordered, and the graph borrows this interval.
            Ok(unsafe { self.pool.driver.build_kernel_graph(stages)? })
        })
    }
}
