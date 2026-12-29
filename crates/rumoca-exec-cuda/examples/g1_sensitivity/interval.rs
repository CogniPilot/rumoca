// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Add the joystick policy boundary to the shared physics interval.

use super::cycle::Ports;
use crate::actor_regression::graph::Plan;
use crate::g1_plant::{DIFF, Interval, Launch, Result, Rule};
use rumoca_exec_cuda::{CUdeviceptr as Ptr, CUmodule, CudaGraph, CudaKernelArgument as Arg};

#[derive(Clone, Copy, PartialEq)]
pub(super) enum Sweep {
    Forward,
    Reverse,
    /// Rematerialization changed the motor command. A slot, if present,
    /// is workspace for the new trajectory and has no reusable contents.
    Rebuild,
}

impl Sweep {
    fn needs_step(self, has_slot: bool) -> bool {
        self != Self::Reverse || !has_slot
    }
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
}

impl Interval<'_> {
    pub(super) fn with_tail(&mut self) -> Result<Ptr> {
        self.tail = self.pool.rows(4 * DIFF)?;
        Ok(self.tail)
    }

    pub(super) fn bind_task(&mut self, module: CUmodule) -> Result<Ports> {
        self.with_motion()?;
        Ports::new(&mut self.pool, module)
    }

    pub(super) fn graph(&self, rule: Rule, task: Option<&Ports>) -> Result<CudaGraph<'_>> {
        let mut launches = Vec::with_capacity(self.frames.len() * 4);
        self.append(&mut launches, rule, task, Sweep::Reverse)?;
        self.capture(&launches)
    }

    pub(super) fn append(
        &self,
        launches: &mut Vec<Launch>,
        rule: Rule,
        task: Option<&Ports>,
        sweep: Sweep,
    ) -> Result<()> {
        if let Some(ports) = task
            && (self.observation.is_none()
                || ports.worlds() != self.pool.worlds()
                || !matches!(rule, Rule::Walking))
        {
            return Err("invalid policy and motion pairing".into());
        }
        let saved = task.and_then(|p| p.saved);
        let status = saved.map_or(self.status, |c| c.status);
        let reverse = sweep != Sweep::Forward;
        if sweep.needs_step(saved.is_some()) {
            if let Some(ports) = task {
                launches.push(ports.motor(saved.map_or(self.frames[0].x, |c| c.input)));
            }
            self.append_step(launches, rule, true, saved)?;
        }
        if let Some(ports) = task {
            let frame = self.frames.last().ok_or("empty interval")?;
            let output = saved.map_or(frame.z, |c| c.output);
            let motion = saved
                .and_then(|c| c.observation)
                .or(self.observation)
                .ok_or("missing motion")?;
            launches.push(ports.finish(output, &motion, self.seed, status, reverse));
        }
        if !reverse {
            return Ok(());
        }
        self.append_pullback(launches, rule, saved)?;
        if let Some(ports) = task {
            launches.push(ports.motor_reverse(self.frames[0].gradient, status));
        }
        Ok(())
    }

    pub(super) fn drain(&self, launches: &mut Vec<Launch>, plan: &mut Plan<'_>) -> Result<()> {
        for op in launches.drain(..) {
            let (function, blocks) = self.resolve(&op)?;
            plan.kernel(
                function,
                [blocks, 1, 1],
                [32, 1, 1],
                op.shared_bytes,
                op.args,
            );
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::Sweep;

    #[test]
    fn only_an_unchanged_primal_can_skip_the_step() {
        for mode in [Sweep::Forward, Sweep::Reverse, Sweep::Rebuild] {
            assert!(mode.needs_step(false));
            assert_eq!(mode.needs_step(true), mode != Sweep::Reverse);
        }
    }
}
