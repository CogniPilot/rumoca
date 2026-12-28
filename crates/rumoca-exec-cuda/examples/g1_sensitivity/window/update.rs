// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A first learner update consumes the resident rollout. The comparison
//! supplies sample order, schedules and static reflection and scale data.
//! Expected actions, targets and learned parameters are read only by checks.
mod check;
mod data;
pub(crate) mod live;
mod quality;
mod repeat;

use super::{CRITIC, METRICS, NU, Plan, Policy, Pool, Ptr, Result, Window, read};
use crate::actor_regression::rollout::{Dense, schedule::Schedule as Deployment};
use crate::{
    action_targets::graph::{Batch as Projection, PARTIAL},
    actor_regression::{
        blas::Blas,
        storage::{Batch, Schedule, Storage},
        train,
        value::Value,
    },
};
use data::Samples;
use quality::Quality;
use repeat::Initial;
use rumoca_exec_cuda::{
    CUstream, CudaDriver, CudaGraph,
    CudaKernelArgument::{Address as A, Float32 as F, Unsigned as U},
};
use std::path::Path;

const ACTOR_STEPS: u32 = 8;
const ACTOR_BATCH: u32 = 16384;
const EPOCHS: u32 = 5;
const MINIBATCHES: u32 = 4;

pub(super) struct Learner {
    actor: Storage<Batch>,
    critic: Storage<Value>,
    head: Dense,
    quality: Quality,
    projection: Projection,
    average: Ptr,
    initial: Initial,
    blas: Blas,
}

impl Learner {
    pub(super) fn new(
        w: &mut Window<'_>,
        dir: &Path,
        library: &Path,
        deployment: &Deployment,
    ) -> Result<Self> {
        let p = w.policy.as_ref().ok_or("missing policy")?;
        let rows = u32::try_from(w.pool.worlds() * w.stages.len())?;
        if !rows.is_multiple_of(MINIBATCHES) {
            return Err("incompatible task or uneven critic minibatches".into());
        }
        let mut sample = Samples::new(dir, &mut w.pool, rows)?;
        let reuse = deployment.actor_pool(rows, ACTOR_BATCH);
        if let Some(pool) = reuse {
            println!(
                "Actor regression reuses {pool} rows across {ACTOR_BATCH} draws per minibatch"
            );
        }
        let a = sample.actor(&p.actor, reuse)?;
        let c = sample.value()?;
        let actor = Storage::allocate(
            w.pool.driver(),
            &p.actor.network,
            a,
            Schedule {
                full_adjoint: false,
                recompute: false,
                batch: ACTOR_BATCH,
                steps: ACTOR_STEPS,
            },
            Some(p.actor.params),
        )?;
        let critic = Storage::allocate(
            w.pool.driver(),
            &p.critic.network,
            c,
            Schedule {
                full_adjoint: false,
                recompute: false,
                batch: rows / MINIBATCHES,
                steps: EPOCHS * MINIBATCHES,
            },
            Some(p.critic.params),
        )?;
        let head = Dense::for_fit(&p.critic.network, &critic, deployment, |size| {
            w.pool.bytes(size)
        })?;
        let projection = Projection {
            rows,
            loss: w.gradient,
            scale: actor.data.scale,
            action: p.nominal,
            weight: actor.data.weight,
            target: actor.data.target,
            norms: w.pool.bytes(4 * rows as usize)?,
            state: w.pool.bytes(32)?,
            partial: w.pool.bytes(4 * PARTIAL as usize)?,
        };
        let average = w.pool.bytes(4 * p.actor.count())?;
        let quality = Quality::new(&mut w.pool, critic.schedule.batch)?;
        let initial = Initial::new(&mut w.pool, p, dir)?;
        let driver = w.pool.driver();
        Ok(Self {
            initial,
            actor,
            critic,
            head,
            quality,
            projection,
            average,
            blas: Blas::open(driver, library, true)?,
        })
    }

    pub(super) fn observations(&self) -> (Ptr, Ptr) {
        (self.actor.data.history.pool, self.actor.data.goals.pool)
    }

    fn prepare<'d>(
        &self,
        w: &Window<'_>,
        p: &Policy,
        driver: &'d CudaDriver,
    ) -> Result<CudaGraph<'d>> {
        let mut plan = Plan::new(driver, p.fit);
        let n = w.pool.worlds() as u32;
        let c = &self.critic;
        plan.map(
            "fit_returns",
            n,
            vec![
                A(w.metrics),
                A(c.data.targets),
                A(self.actor.data.paired),
                U(n),
                U(w.stages.len() as u32),
                U(METRICS as u32),
                F(0.99),
                F(0.95),
                A(c.state),
            ],
        )?;
        let width = CRITIC as u32;
        let rows = self.projection.rows;
        plan.map(
            "fit_normalize",
            rows * width,
            vec![
                A(w.pre),
                A(p.norm),
                A(c.data.features),
                A(0),
                F(1e-5),
                F(10.),
                U(rows),
                U(width),
                U(width),
                A(c.state),
                U(2),
            ],
        )?;
        self.score(&mut plan, false)?;
        plan.capture(&self.blas)
    }

    fn finish<'d>(
        &self,
        w: &Window<'_>,
        p: &Policy,
        driver: &'d CudaDriver,
        decay: Ptr,
    ) -> Result<CudaGraph<'d>> {
        let mut plan = Plan::new(driver, p.fit);
        self.score(&mut plan, true)?;
        let count = u32::try_from(p.actor.count())?;
        let inputs = vec![
            A(p.actor.params),
            A(self.average),
            F(0.1),
            U(count),
            A(self.actor.state),
            A(decay),
        ];
        plan.map("fit_average", count, inputs)?;
        let width = CRITIC as u32;
        plan.grid(
            "fit_statistics",
            [width, 1, 1],
            vec![
                A(w.critic),
                A(p.norm),
                U(self.projection.rows),
                U(width),
                F(0.01),
                F(1e-6),
                A(self.critic.state),
            ],
        )?;
        plan.capture(&self.blas)
    }

    fn graphs<'d>(
        &self,
        w: &Window<'_>,
        p: &Policy,
        driver: &'d CudaDriver,
        decay: Ptr,
    ) -> Result<[CudaGraph<'d>; 5]> {
        let projection = self.projection.graph(driver, p.target, NU as u32, 0.03)?;
        let prepare = self.prepare(w, p, driver)?;
        let actor = train::build(
            driver,
            p.fit,
            &self.blas,
            &p.actor.network,
            &self.actor,
            ACTOR_STEPS,
        )?;
        let critic = train::plan_with(
            driver,
            p.fit,
            &self.head.network,
            &self.critic,
            EPOCHS * MINIBATCHES,
            |plan| self.head.predict(plan, &self.critic),
        )?
        .capture(&self.blas)?;
        let finish = self.finish(w, p, driver, decay)?;
        Ok([projection, prepare, actor, critic, finish])
    }

    pub(super) fn run(
        &self,
        w: &Window<'_>,
        dir: &Path,
        window: &CudaGraph<'_>,
        repeats: u32,
    ) -> Result<()> {
        let p = w.policy.as_ref().ok_or("empty policy")?;
        let graphs = self.graphs(w, p, w.pool.driver(), 0)?;
        let reset = self.initial.graph(w.pool.driver(), self, p)?;
        // SAFETY: the checked policy window has already completed. Reset only
        // the persistent learner state before consuming its observations.
        unsafe { reset.enqueue(CUstream::null())? };
        for phase in &graphs {
            // SAFETY: The modules, BLAS handle, graph and all backing buffers
            // live through the synchronous status checks on the same stream.
            unsafe {
                phase.enqueue(CUstream::null())?;
            }
        }
        self.verify(w.pool.driver(), p, dir)?;
        if repeats > 0 {
            self.replay(w, window, &graphs, &reset, repeats)?;
            self.verify(w.pool.driver(), p, dir)?;
        }
        Ok(())
    }
}
