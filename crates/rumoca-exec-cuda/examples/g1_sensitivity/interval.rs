// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Kernel schedule for a held command. Keep the accepted active set for
//! each tick until the interval is pulled back. Reuse a single dual scratch
//! because the backward sweep is serial in time.
use super::cycle::Ports;
use super::{DIFF, INPUT, OBSERVATION, OUTPUT, Result, Rule, STATE};
use crate::actor_regression::graph::Plan;
use rumoca_exec_cuda::{
    CUdeviceptr as Ptr, CUfunction, CUmodule, CudaDriver, CudaGraph, CudaKernelArgument as Arg,
    CudaKernelStage,
};

struct Layout {
    dual: usize,
    exchange: usize,
}

impl Layout {
    fn load(driver: &CudaDriver, module: CUmodule) -> Result<Self> {
        let (address, len) = driver.module_global(module, "G1Split_interval_layout")?;
        let mut raw = [0; 8 * 4];
        if len != raw.len() {
            return Err("invalid sensitivity layout header".into());
        }
        driver.copy_bytes_d2h(&mut raw, address)?;
        let mut words = [0; 8];
        for (word, &bytes) in words.iter_mut().zip(raw.as_chunks::<4>().0) {
            *word = u32::from_le_bytes(bytes) as usize;
        }
        if words[..6]
            != [
                3,
                INPUT * 4,
                OUTPUT * 4,
                STATE * 4,
                DIFF * 4,
                OBSERVATION * 4,
            ]
            || words[6..]
                .iter()
                .any(|s| !(4..=1 << 22).contains(s) || !s.is_multiple_of(4))
        {
            return Err(format!("incompatible interval layout {words:?}").into());
        }
        Ok(Self {
            dual: words[6],
            exchange: words[7],
        })
    }
}

pub(super) struct Pool<'d> {
    driver: &'d CudaDriver,
    n: usize,
    allocations: Vec<Ptr>,
}

impl<'d> Pool<'d> {
    pub(super) fn new(driver: &'d CudaDriver, n: usize) -> Self {
        Self {
            driver,
            n,
            allocations: Vec::new(),
        }
    }

    pub(super) fn driver(&self) -> &CudaDriver {
        self.driver
    }
    pub(super) fn worlds(&self) -> usize {
        self.n
    }
    pub(super) fn rows(&mut self, width: usize) -> Result<Ptr> {
        let len = width
            .checked_mul(self.n)
            .ok_or("interval buffer overflow")?;
        self.bytes(len)
    }
    pub(super) fn bytes(&mut self, len: usize) -> Result<Ptr> {
        let ptr = self.driver.alloc_bytes(len)?;
        self.allocations.push(ptr);
        Ok(ptr)
    }
}

impl Drop for Pool<'_> {
    fn drop(&mut self) {
        for ptr in self.allocations.drain(..) {
            let _ = self.driver.free(ptr);
        }
    }
}

#[derive(Clone, Copy)]
pub(super) struct Frame {
    pub(super) x: Ptr,
    pub(super) z: Ptr,
    system: Ptr,
    pub(super) gradient: Ptr,
}

pub(super) struct Observation {
    pub(super) value: Ptr,
    pub(super) cotangent: Ptr,
    pub(super) combined: Ptr,
}

pub(super) struct Interval<'d> {
    pool: Pool<'d>,
    module: CUmodule,
    pub(super) frames: Vec<Frame>,
    pub(super) seed: Ptr,
    tail: Ptr,
    pub(super) observation: Option<Observation>,
    task: Option<Ports>,
    pub(super) status: Ptr,
    dual: Ptr,
}

pub(super) struct Launch {
    task: Option<CUmodule>,
    name: &'static str,
    args: Vec<Arg>,
}

impl Launch {
    pub(super) fn task(module: CUmodule, name: &'static str, addresses: &[Ptr], n: u32) -> Self {
        let mut op = Self::new(name, addresses);
        op.task = Some(module);
        op.args.push(Arg::Unsigned(n));
        op
    }

    pub(super) fn indexed(
        module: CUmodule,
        name: &'static str,
        addresses: &[Ptr],
        shape: &[u32],
    ) -> Self {
        let mut op = Self::new(name, addresses);
        op.task = Some(module);
        op.args.extend(shape.iter().copied().map(Arg::Unsigned));
        op
    }

    fn new(name: &'static str, addresses: &[Ptr]) -> Self {
        Self {
            task: None,
            name,
            args: addresses.iter().copied().map(Arg::Address).collect(),
        }
    }
}

impl<'d> Interval<'d> {
    pub(super) fn new(
        driver: &'d CudaDriver,
        module: CUmodule,
        n: usize,
        ticks: usize,
    ) -> Result<Self> {
        if !(1..=1 << 20).contains(&n) || !(1..=1024).contains(&ticks) {
            return Err("invalid interval shape".into());
        }
        let layout = Layout::load(driver, module)?;
        let mut pool = Pool::new(driver, n);
        let seed = pool.rows(4 * STATE)?;
        let status = pool.rows(4)?;
        let dual = pool.rows(layout.dual)?;
        let mut frames = Vec::with_capacity(ticks);
        for _ in 0..ticks {
            frames.push(Frame {
                x: pool.rows(4 * INPUT)?,
                z: pool.rows(4 * OUTPUT)?,
                system: pool.rows(layout.exchange)?,
                gradient: pool.rows(4 * DIFF)?,
            });
        }
        Ok(Self {
            pool,
            module,
            frames,
            seed,
            observation: None,
            task: None,
            tail: 0,
            status,
            dual,
        })
    }

    pub(super) fn with_tail(&mut self) -> Result<Ptr> {
        self.tail = self.pool.rows(4 * DIFF)?;
        Ok(self.tail)
    }

    pub(super) fn with_motion(&mut self) -> Result<Ptr> {
        let cotangent = self.pool.rows(4 * OBSERVATION)?;
        self.observation = Some(Observation {
            value: self.pool.rows(4 * OBSERVATION)?,
            cotangent,
            combined: self.pool.rows(4 * STATE)?,
        });
        Ok(cotangent)
    }

    fn forward(&self, launches: &mut Vec<Launch>, rule: Rule) {
        for (i, &Frame { x, z, system, .. }) in self.frames.iter().enumerate() {
            let next = self.frames.get(i + 1).map_or(0, |f| f.x);
            let mut assemble = Launch::new("system", &[x, system, self.status]);
            assemble.args.push(Arg::Unsigned(i as u32));
            assemble
                .args
                .push(Arg::Unsigned(u32::from(matches!(rule, Rule::Walking))));
            launches.push(assemble);
            launches.push(Launch::new("step", &[x, system, z, self.status, next]));
        }
    }

    fn reverse(&self, launches: &mut Vec<Launch>, rule: Rule) {
        let seed = self.observation.as_ref().map_or(self.seed, |o| o.combined);
        let mut tail = self.tail;
        for &Frame {
            x,
            z,
            system,
            gradient,
        } in self.frames.iter().rev()
        {
            launches.push(Launch::new(
                "dual",
                &[x, system, z, seed, self.dual, gradient, self.status, tail],
            ));
            let mut vjp = Launch::new(
                "gradient",
                &[x, system, z, self.dual, gradient, self.status],
            );
            vjp.args
                .push(Arg::Unsigned(u32::from(matches!(rule, Rule::Walking))));
            vjp.args.push(Arg::Address(tail));
            launches.push(vjp);
            tail = gradient;
        }
    }

    pub(super) fn bind_task(&mut self, module: CUmodule) -> Result<()> {
        self.with_motion()?;
        self.task = Some(Ports::new(&mut self.pool, module)?);
        Ok(())
    }

    pub(super) fn task(&self) -> Result<&Ports> {
        self.task
            .as_ref()
            .ok_or_else(|| "missing policy boundary".into())
    }

    pub(super) fn graph(&self, rule: Rule) -> Result<CudaGraph<'_>> {
        let mut launches = Vec::with_capacity(self.frames.len() * 4);
        self.append(&mut launches, rule, self.task.as_ref(), true)?;
        self.capture(&launches)
    }

    pub(super) fn append(
        &self,
        launches: &mut Vec<Launch>,
        rule: Rule,
        task: Option<&Ports>,
        reverse: bool,
    ) -> Result<()> {
        if let Some(ports) = task {
            if self.observation.is_none()
                || ports.worlds() != self.pool.n
                || !matches!(rule, Rule::Walking)
            {
                return Err("invalid policy and motion pairing".into());
            }
            launches.push(ports.motor(self.frames[0].x));
        }
        self.forward(launches, rule);
        if let Some(o) = &self.observation {
            let frame = self.frames.last().ok_or("empty interval")?;
            launches.push(Launch::new(
                "observe",
                &[frame.x, frame.z, o.value, self.status],
            ));
            if let Some(ports) = task {
                launches.push(ports.finish(frame.z, o, self.seed, self.status, reverse));
            }
            if !reverse {
                return Ok(());
            }
            launches.push(Launch::new(
                "observe_reverse",
                &[
                    frame.x,
                    frame.z,
                    o.cotangent,
                    self.seed,
                    o.combined,
                    self.status,
                ],
            ));
        }
        self.reverse(launches, rule);
        if let Some(ports) = task {
            launches.push(ports.motor_reverse(self.frames[0].gradient, self.status));
        }
        Ok(())
    }

    fn resolve(&self, op: &Launch) -> Result<(CUfunction, u32)> {
        let driver = self.pool.driver;
        let rows = u32::try_from(self.pool.n)?;
        let (function, blocks) = match op.task {
            Some(module) => (driver.get_function(module, op.name)?, rows.div_ceil(32)),
            None => (
                driver.get_function(self.module, &format!("G1Split_{}", op.name))?,
                rows,
            ),
        };
        Ok((function, blocks))
    }

    pub(super) fn drain(&self, launches: &mut Vec<Launch>, plan: &mut Plan<'_>) -> Result<()> {
        for op in launches.drain(..) {
            let (function, blocks) = self.resolve(&op)?;
            plan.kernel(function, [blocks, 1, 1], [32, 1, 1], op.args);
        }
        Ok(())
    }

    pub(super) fn capture(&self, launches: &[Launch]) -> Result<CudaGraph<'_>> {
        let driver = self.pool.driver;
        let order: Vec<_> = (0..launches.len()).collect();
        let mut stages = Vec::with_capacity(launches.len());
        for (i, op) in launches.iter().enumerate() {
            let (function, blocks) = self.resolve(op)?;
            stages.push(CudaKernelStage {
                function,
                grid: [blocks, 1, 1],
                block: [32, 1, 1],
                shared_bytes: 0,
                arguments: &op.args,
                predecessors: &order[i.saturating_sub(1)..i],
            });
        }
        // SAFETY: the layout was checked before allocation. Physics uses one warp per world
        // and task arithmetic uses one thread per world.
        // All dependent stages are ordered, and the graph borrows this interval.
        Ok(unsafe { driver.build_kernel_graph(&stages)? })
    }
}
