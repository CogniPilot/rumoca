// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Retain the solver checkpoints across decisions. The live Newton workspace
//! is shared by all ticks of a world, including the reverse sweep.
use super::{
    A, Blas, CudaDriver, CudaGraph, F, H, Modules, Pass, Plan, Pool, Ptr, Result, Tape, U, Weights,
    enqueue,
};
use crate::{
    action_targets::graph::PROJECTION,
    g1_plant::{Interval, Rule, checkpoint::Checkpoint},
};
use rumoca_exec_cuda::CUmodule;

pub(super) struct Rollout<'a> {
    forward: CudaGraph<'a>,
    evaluate: CudaGraph<'a>,
    step: CudaGraph<'a>,
    record: CudaGraph<'a>,
    replay: CudaGraph<'a>,
    seed: CudaGraph<'a>,
    pull: CudaGraph<'a>,
    back: CudaGraph<'a>,
}

pub(super) struct Session<'a, 'd> {
    pub driver: &'a CudaDriver,
    pub m: Modules,
    pub blas: &'a Blas,
    pub t: &'a Tape,
    pub physics: &'a Interval<'d>,
    pub actor: &'a Weights,
    pub critic: &'a Weights,
    pub stats: Ptr,
}

struct Work {
    saved: Checkpoint,
    base: Ptr,
    stride: u32,
    actor: Pass,
    critic: Pass,
    forces: Ptr,
    obs: Ptr,
    slope: Ptr,
    motor: Ptr,
    loss: Ptr,
    norms: Ptr,
    projection: Ptr,
}

impl<'a> Session<'a, '_> {
    pub(super) fn capture(
        &self,
        pool: &mut Pool<'_>,
        words: usize,
        cache_products: bool,
    ) -> Result<Rollout<'a>> {
        let n = self.t.n;
        let stride = u32::try_from(4 * words * 4 * n as usize)?;
        let saved = Checkpoint {
            slot: pool.bytes(8)?,
            input: self.physics.frames[0].x,
            output: self.physics.frames[3].z,
            observation: None,
            status: self.physics.status,
        };
        let mut actor = Pass::new(pool, self.actor, n)?;
        if cache_products {
            actor.cache_products(pool, self.actor, self.t.clock, H)?;
        }
        let w = Work {
            saved,
            stride,
            base: pool.bytes(stride as usize * H as usize)?,
            actor,
            critic: Pass::new(pool, self.critic, n)?,
            forces: pool.rows(320 * 4)?,
            obs: pool.rows(918 * 4)?,
            slope: pool.rows(918 * 4)?,
            motor: pool.rows(29 * 4)?,
            loss: pool.rows(29 * 4)?,
            norms: pool.rows(4)?,
            projection: pool.bytes(PROJECTION)?,
        };
        let mut ops = Vec::new();
        self.physics
            .append_step(&mut ops, Rule::Exact, true, Some(saved))?;
        self.physics
            .append_box_loads(&mut ops, w.forces, Some(saved))?;
        let step = self.physics.capture(&ops)?;
        ops.clear();
        self.physics
            .append_pullback(&mut ops, Rule::Exact, Some(saved))?;
        let pull = self.physics.capture(&ops)?;
        Ok(Rollout {
            forward: self.forward(&w, false)?,
            evaluate: self.forward(&w, true)?,
            step,
            record: self.record(&w)?,
            replay: self.replay(&w)?,
            seed: self.seed(&w)?,
            pull,
            back: self.back(&w)?,
        })
    }

    fn tick(&self, p: &mut Plan<'_>, reverse: bool) -> Result<()> {
        p.kernel(
            self.driver.get_function(self.m.task, "carry_tick")?,
            [1; 3],
            [1; 3],
            0,
            vec![A(self.t.ptr), U(reverse.into())],
        );
        Ok(())
    }

    fn forward(&self, w: &Work, avg: bool) -> Result<CudaGraph<'a>> {
        let n = self.t.n;
        let mut p = Plan::new(self.driver, self.m.task);
        p.map_worlds(
            "carry_observe",
            n,
            self.t.task_block,
            vec![A(self.t.ptr), U(n)],
        )?;
        p.grid(
            "carry_inputs",
            [n, 1, 1],
            vec![A(self.t.ptr), U(n), A(w.actor.input), A(w.actor.history)],
        )?;
        p.bind_module(self.m.fit);
        w.actor.predict(&mut p, self.actor, avg)?;
        p.bind_module(self.m.task);
        p.grid(
            "carry_slot",
            [1, 1, 1],
            vec![A(self.t.ptr), A(w.base), U(w.stride), A(w.saved.slot)],
        )?;
        p.map_worlds(
            "carry_command",
            n,
            self.t.task_block,
            vec![
                A(self.t.ptr),
                U(n),
                A(w.actor.prediction),
                A(self.physics.frames[0].x),
            ],
        )?;
        p.capture(self.blas)
    }

    fn record(&self, w: &Work) -> Result<CudaGraph<'a>> {
        let n = self.t.n;
        let mut p = Plan::new(self.driver, self.m.task);
        p.map_worlds(
            "carry_finish",
            n,
            self.t.task_block,
            vec![
                A(self.t.ptr),
                U(n),
                A(self.physics.frames[3].z),
                A(w.forces),
                A(self.physics.status),
            ],
        )?;
        p.grid(
            "carry_record",
            [n, 1, 1],
            vec![A(self.t.ptr), U(n), U(self.t.replay.slots())],
        )?;
        self.tick(&mut p, false)?;
        p.capture(self.blas)
    }

    fn replay(&self, w: &Work) -> Result<CudaGraph<'a>> {
        let n = self.t.n;
        let mut p = Plan::new(self.driver, self.m.task);
        self.tick(&mut p, true)?;
        p.grid(
            "carry_slot",
            [1, 1, 1],
            vec![A(self.t.ptr), A(w.base), U(w.stride), A(w.saved.slot)],
        )?;
        p.map_worlds(
            "carry_command",
            n,
            self.t.task_block,
            vec![A(self.t.ptr), U(n), A(0), A(self.physics.frames[0].x)],
        )?;
        p.grid(
            "carry_recompute",
            [n, 1, 1],
            vec![
                A(self.t.ptr),
                U(n),
                A(w.actor.input),
                A(w.actor.history),
                A(w.obs),
                A(w.critic.seed),
                U(H),
            ],
        )?;
        p.bind_module(self.m.fit);
        w.actor.forward(&mut p, self.actor, false)?;
        p.map(
            "fit_normalize",
            n * 918,
            vec![
                A(w.obs),
                A(self.stats),
                A(w.critic.input),
                A(w.slope),
                F(1e-5),
                F(10.),
                U(n),
                U(918),
                U(918),
                A(self.critic.state),
                U(2),
            ],
        )?;
        w.critic.forward(&mut p, self.critic, false)?;
        w.critic.reverse(&mut p, self.critic, None)?;
        p.capture(self.blas)
    }

    fn seed(&self, w: &Work) -> Result<CudaGraph<'a>> {
        let n = self.t.n;
        let mut p = Plan::new(self.driver, self.m.task);
        p.map_worlds(
            "carry_seed",
            n,
            self.t.task_block,
            vec![
                A(self.t.ptr),
                U(n),
                A(w.critic.prediction),
                A(w.critic.input_bar),
                A(w.slope),
                A(self.physics.seed),
                A(w.motor),
            ],
        )?;
        p.capture(self.blas)
    }

    fn back(&self, w: &Work) -> Result<CudaGraph<'a>> {
        let n = self.t.n;
        let mut p = Plan::new(self.driver, self.m.task);
        p.map_worlds(
            "carry_control_pull",
            n,
            self.t.task_block,
            vec![
                A(self.t.ptr),
                U(n),
                A(self.physics.frames[0].gradient),
                A(w.motor),
                A(w.loss),
                A(self.physics.status),
            ],
        )?;
        clip(&mut p, self.driver, self.m.targets, w, n, self.t.error)?;
        p.bind_module(self.m.fit);
        w.actor.reverse(&mut p, self.actor, None)?;
        p.bind_module(self.m.task);
        p.grid(
            "carry_shift",
            [n, 1, 1],
            vec![
                A(self.t.ptr),
                U(n),
                A(w.actor.input_bar),
                A(w.actor.history_bar),
            ],
        )?;
        p.capture(self.blas)
    }
}

fn clip(
    p: &mut Plan<'_>,
    driver: &CudaDriver,
    module: CUmodule,
    w: &Work,
    n: u32,
    error: Ptr,
) -> Result<()> {
    p.bind_module(module);
    p.map(
        "target_lengths",
        n,
        vec![A(w.loss), A(w.norms), U(n), A(w.projection)],
    )?;
    p.grid(
        "target_middle",
        [2, 1, 1],
        vec![A(w.norms), U(n), A(w.projection)],
    )?;
    p.kernel(
        driver.get_function(module, "target_limit")?,
        [1; 3],
        [1; 3],
        0,
        vec![A(w.projection), F(3.)],
    );
    p.map(
        "target_clip",
        n,
        vec![
            A(w.loss),
            A(w.norms),
            A(w.projection),
            A(w.actor.seed),
            A(error),
            U(n),
        ],
    )
}

impl Rollout<'_> {
    pub(super) fn forward(&self, steps: u32, avg: bool) -> Result<()> {
        for _ in 0..steps {
            enqueue(if avg { &self.evaluate } else { &self.forward })?;
            enqueue(&self.step)?;
            enqueue(&self.record)?;
        }
        Ok(())
    }

    pub(super) fn reverse(&self) -> Result<()> {
        for _ in 0..H {
            for graph in [&self.replay, &self.seed, &self.pull, &self.back] {
                enqueue(graph)?;
            }
        }
        Ok(())
    }
}
