// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Retain the solver checkpoints across decisions. The live Newton workspace
//! is shared by all ticks of a world, including the reverse sweep.
use super::{
    A, Blas, Checkpoints, CudaDriver, CudaGraph, F, H, LIVE_GOALS, Modules, Pass, Plan, Pool, Ptr,
    Result, Search, SliceId, Tape, U, Weights, enqueue,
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
    cost: Option<CudaGraph<'a>>,
    replay: CudaGraph<'a>,
    seed: CudaGraph<'a>,
    pull: CudaGraph<'a>,
    back: CudaGraph<'a>,
    pub(super) slice: Option<SliceId>,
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
    cost: Option<Ptr>,
    motor: Ptr,
    loss: Ptr,
    norms: Ptr,
    projection: Ptr,
}

impl<'a> Session<'a, '_> {
    pub(super) fn capture(
        &self,
        pool: &mut Pool<'_>,
        checkpoints: &Checkpoints,
        cache_products: bool,
        recompute_mask: u64,
        search: Option<&Search>,
    ) -> Result<Rollout<'a>> {
        let n = self.t.n;
        let saved = Checkpoint {
            slot: pool.bytes(8)?,
            input: self.physics.frames[0].x,
            output: self.physics.frames[3].z,
            observation: None,
            status: self.physics.status,
        };
        let window = cache_products.then_some((self.t.clock, H));
        let actor = Pass::frozen(pool, self.actor, n, self.m.fit, window, recompute_mask)?;
        let w = Work {
            saved,
            stride: checkpoints.stride,
            base: checkpoints.base,
            actor,
            critic: Pass::frozen(pool, self.critic, n, self.m.fit, None, 0)?,
            forces: pool.rows(320 * 4)?,
            obs: pool.rows(918 * 4)?,
            slope: pool.rows(918 * 4)?,
            cost: self
                .driver
                .has_function(self.m.task, "carry_cost_pull")?
                .then(|| pool.rows(4 * 142 * H as usize))
                .transpose()?,
            motor: pool.rows(29 * 4)?,
            loss: pool.rows(29 * 4)?,
            norms: pool.rows(4)?,
            projection: pool.bytes(PROJECTION)?,
        };
        let mut ops = Vec::new();
        self.physics.append_step_with_loads(
            &mut ops,
            Rule::Exact,
            true,
            Some(saved),
            Some(w.forces),
        )?;
        let step = self.physics.capture(&ops)?;
        ops.clear();
        self.physics
            .append_pullback(&mut ops, Rule::Exact, Some(saved))?;
        let pull = self.physics.capture(&ops)?;
        let forward = self.forward(&w, false)?;
        let evaluate = self.forward(&w, true)?;
        let record = self.record(&w)?;
        let cost = w.cost.map(|cost| self.cost_pull(cost)).transpose()?;
        let replay = self.replay(&w)?;
        let seed = self.seed(&w)?;
        let (back, slice) = self.back(&w, search)?;
        Ok(Rollout {
            forward,
            evaluate,
            step,
            record,
            cost,
            replay,
            seed,
            pull,
            back,
            slice,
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

    fn cost_pull(&self, cost: Ptr) -> Result<CudaGraph<'a>> {
        let n = self.t.n;
        let mut p = Plan::new(self.driver, self.m.task);
        p.map_worlds(
            "carry_cost_pull",
            n * H,
            self.t.task_block,
            vec![A(self.t.ptr), U(n), U(n * H), A(cost)],
        )?;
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
        // Interior recomputations restore their input from a cached
        // predecessor. Only external inputs and the history splice need
        // actor data from the task. Older modules always write both.
        let restore = self.t.replay.packed() && !w.actor.needs_inputs(self.actor);
        p.grid(
            "carry_recompute",
            [n, 1, 1],
            vec![
                A(self.t.ptr),
                U(n),
                A(if restore { 0 } else { w.actor.input }),
                A(if restore { 0 } else { w.actor.history }),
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
        let mut args = vec![
            A(self.t.ptr),
            U(n),
            A(w.critic.prediction),
            A(w.critic.input_bar),
            A(w.slope),
            A(self.physics.seed),
            A(w.motor),
        ];
        let name = if let Some(cost) = w.cost {
            args.push(A(cost));
            "carry_seed_from_cost"
        } else {
            "carry_seed"
        };
        p.map_worlds(name, n, self.t.task_block, args)?;
        p.capture(self.blas)
    }

    fn back(&self, w: &Work, search: Option<&Search>) -> Result<(CudaGraph<'a>, Option<SliceId>)> {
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
        let bound = search
            .map(|s| {
                w.actor
                    .input_slice(&mut p, self.actor, self.blas, s, LIVE_GOALS)
            })
            .transpose()?;
        p.bind_module(self.m.task);
        p.grid(
            "carry_shift",
            [n, 1, 1],
            vec![
                A(self.t.ptr),
                U(n),
                A(bound.as_ref().map_or(w.actor.input_bar, |b| b.input_bar)),
                A(w.actor.history_bar),
            ],
        )?;
        let id = bound.as_ref().map(|b| b.id);
        let graph = match bound {
            Some(b) => b.capture(&p, self.blas)?,
            None => p.capture(self.blas)?,
        };
        Ok((graph, id))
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
        if let Some(cost) = &self.cost {
            enqueue(cost)?;
        }
        for _ in 0..H {
            for graph in [&self.replay, &self.seed, &self.pull, &self.back] {
                enqueue(graph)?;
            }
        }
        Ok(())
    }
}
