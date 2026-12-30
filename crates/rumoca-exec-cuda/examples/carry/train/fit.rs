// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Project the raw action cotangents once, then fit the policy and value function.
use super::{
    A, Checkpoints, CudaDriver, CudaGraph, F, H, Optimizer, Pass, Plan, Pool, Ptr, Result, Rng,
    Session, Tape, U, Weights, enqueue, workspace::Scratch,
};
use crate::{
    action_targets::graph::{Batch, PARTIAL, PROJECTION},
    actor_regression::graph::BLOCK,
};

const OBS_WIDTH: u32 = 918;
const WARP: u32 = 32;
const CRITIC_EPOCHS: u32 = 5;
const CRITIC_BATCHES: u32 = 4;

// Each lane writes two FP32 partials per column into the expired
// rows-by-columns FP32 observation buffer.
fn chain_grid(rows: u32) -> Option<[u32; 3]> {
    const {
        assert!(BLOCK.is_multiple_of(WARP));
    }
    (rows >= 2 * BLOCK).then_some([OBS_WIDTH.div_ceil(WARP), WARP, 1])
}

pub(super) struct Fit<'a> {
    project: CudaGraph<'a>,
    prepare: CudaGraph<'a>,
    policy: CudaGraph<'a>,
    value: CudaGraph<'a>,
    finish: CudaGraph<'a>,
    actor: Optimizer,
    critic: Optimizer,
    decay: Ptr,
    summary: Ptr,
    rows: u32,
}

struct Targets {
    scratch: Scratch,
    batch: Batch,
    returns: Ptr,
    normalized: Ptr,
    history: Ptr,
    goal: Ptr,
    symmetry: Ptr,
    decay: Ptr,
}

impl Targets {
    fn new(pool: &mut Pool<'_>, t: &Tape, mut scratch: Scratch) -> Result<Self> {
        let rows = H * t.n;
        let mut buf = |w: usize| scratch.bytes(pool, w * rows as usize);
        let returns = buf(4)?;
        let normalized = buf(2 * OBS_WIDTH as usize)?;
        let symmetry = buf(4)?;
        let (history, goal) = if t.replay.packed() {
            (buf(2 * super::HISTORY as usize)?, buf(2 * 786)?)
        } else {
            (t.history, t.goal)
        };
        let batch = Batch {
            rows,
            loss: t.gradient,
            scale: t.scale,
            action: t.action,
            weight: buf(4)?,
            target: buf(4 * 29)?,
            norms: buf(4)?,
            state: pool.bytes(PROJECTION)?,
            partial: pool.bytes(4 * PARTIAL as usize)?,
        };
        Ok(Self {
            batch,
            scratch,
            returns,
            normalized,
            history,
            goal,
            symmetry,
            decay: pool.bytes(4)?,
        })
    }
}

impl<'a> Session<'a, '_> {
    // Both regressions may overwrite this buffer after normalization.
    // Their actor inputs are gathered separately and stay live until fit.
    fn prepare_inputs(&self, pool: &mut Pool<'_>, p: &mut Plan<'_>, d: &Targets) -> Result<Ptr> {
        if !self.t.replay.collect_pre() {
            return Ok(self.t.pre);
        }
        let rows = H * self.t.n;
        let gathered = d
            .scratch
            .regression()
            .bytes(pool, rows as usize * OBS_WIDTH as usize * 4)?;
        p.bind_module(self.m.task);
        let mut args = vec![A(self.t.ptr), U(self.t.n), A(gathered)];
        let name = if self.t.replay.packed() {
            args.extend([A(d.goal), A(d.history)]);
            "carry_collect_inputs"
        } else {
            "carry_collect_pre"
        };
        p.grid(name, [rows, 1, 1], args)?;
        p.bind_module(self.m.fit);
        Ok(gathered)
    }

    pub(super) fn fit(
        &self,
        pool: &mut Pool<'_>,
        batch: u32,
        checkpoints: &Checkpoints,
    ) -> Result<Fit<'a>> {
        let d = Targets::new(pool, self.t, checkpoints.after_reverse()?)?;
        let rows = H * self.t.n;
        let actor = Optimizer::new(pool, self.actor, batch, 8)?;
        let critic = Optimizer::new(
            pool,
            self.critic,
            rows / CRITIC_BATCHES,
            CRITIC_BATCHES * CRITIC_EPOCHS,
        )?;
        let project = d.batch.graph(self.driver, self.m.targets, 29, 0.03)?;
        let mut p = Plan::new(self.driver, self.m.fit);
        p.map(
            "fit_returns",
            self.t.n,
            vec![
                A(self.t.metrics),
                A(d.returns),
                A(d.symmetry),
                U(self.t.n),
                U(H),
                U(8),
                F(0.99),
                F(0.95),
                A(self.critic.state),
            ],
        )?;
        let pre = self.prepare_inputs(pool, &mut p, &d)?;
        p.map(
            "fit_normalize",
            rows * OBS_WIDTH,
            vec![
                A(pre),
                A(self.stats),
                A(d.normalized),
                A(0),
                F(1e-5),
                F(10.),
                U(rows),
                U(OBS_WIDTH),
                U(OBS_WIDTH),
                A(self.critic.state),
                U(2),
            ],
        )?;
        let prepare = p.capture(self.blas)?;
        let policy = self.regress(pool, &actor, self.actor, &d, true)?;
        let value = self.regress(pool, &critic, self.critic, &d, false)?;
        let mut p = Plan::new(self.driver, self.m.fit);
        self.actor.update_average(&mut p, d.decay)?;
        self.statistics(&mut p, pre)?;
        let finish = p.capture(self.blas)?;
        Ok(Fit {
            project,
            prepare,
            policy,
            value,
            finish,
            actor,
            critic,
            decay: d.decay,
            summary: d.batch.state,
            rows,
        })
    }

    // After regression the expired gather storage holds either all post-step
    // observations or just the lane sums and squares per column.
    fn statistics(&self, p: &mut Plan<'_>, pre: Ptr) -> Result<()> {
        let rows = H * self.t.n;
        let mut join = "fit_statistics";
        let post = if self.t.replay.packed() {
            p.bind_module(self.m.task);
            if let Some(grid) = chain_grid(rows)
                && self.driver.has_function(self.m.task, "carry_post_chains")?
                && self
                    .driver
                    .has_function(self.m.fit, "fit_statistics_join")?
            {
                p.grid(
                    "carry_post_chains",
                    grid,
                    vec![A(self.t.ptr), U(rows), A(pre)],
                )?;
                join = "fit_statistics_join";
            } else {
                p.grid(
                    "carry_collect_post",
                    [rows, 1, 1],
                    vec![A(self.t.ptr), A(pre)],
                )?;
            }
            p.bind_module(self.m.fit);
            pre
        } else {
            self.t.post
        };
        p.grid(
            join,
            [OBS_WIDTH, 1, 1],
            vec![
                A(post),
                A(self.stats),
                U(rows),
                U(OBS_WIDTH),
                F(0.01),
                F(1e-6),
                A(self.critic.state),
            ],
        )
    }

    fn regress(
        &self,
        pool: &mut Pool<'_>,
        opt: &Optimizer,
        w: &Weights,
        d: &Targets,
        actor: bool,
    ) -> Result<CudaGraph<'a>> {
        let mut p = Plan::new(self.driver, self.m.fit);
        let n = opt.batch;
        let mut scratch = d.scratch.regression();
        let pass = Pass::allocate(w, n, &p, |bytes| scratch.bytes(pool, bytes))?;
        opt.select(&mut p, w)?;
        let mut pick = |from, to, width| {
            p.map(
                "fit_pick",
                n * width,
                vec![A(from), A(opt.ids), A(to), U(n), U(width)],
            )
        };
        if actor {
            pick(d.history, pass.history, 957)?;
            pick(d.goal, pass.input, 786)?;
        } else {
            pick(d.normalized, pass.input, OBS_WIDTH)?;
        }
        pass.forward(&mut p, w, false)?;
        if actor {
            let weight = d.batch.weight;
            p.grid(
                "fit_counts",
                [1, 1, 1],
                vec![A(opt.ids), A(weight), A(weight), U(n), A(w.state)],
            )?;
            p.map(
                "fit_loss",
                n * 29,
                vec![
                    A(pass.prediction),
                    A(d.batch.target),
                    A(self.t.scale),
                    A(opt.ids),
                    A(weight),
                    A(weight),
                    A(0),
                    A(opt.loss),
                    A(pass.seed),
                    U(n),
                    U(29),
                    F(0.),
                    A(w.state),
                ],
            )?;
        } else {
            p.map(
                "fit_value",
                n,
                vec![
                    A(pass.prediction),
                    A(d.returns),
                    A(opt.ids),
                    U(n),
                    A(opt.loss),
                    A(pass.seed),
                    A(w.state),
                ],
            )?;
        }
        pass.reverse(&mut p, w, Some(opt.gradient))?;
        opt.update(&mut p, w)?;
        p.capture(self.blas)
    }
}

fn learning_rates(it: u32, steps: u32, lr: f32) -> Vec<f32> {
    (0..steps)
        .map(|k| {
            let u = it as f32 + k as f32 / steps as f32;
            let boost = if steps == 8 {
                1. - (2. / 3.) * ((u - 500.) / 300.).clamp(0., 1.)
            } else {
                1.
            };
            lr * boost * (u / 100.).min(1.)
        })
        .collect()
}

// Draw both sets of indices while the device is still running the reverse
// graph. The first synchronous host copy would otherwise stall the shuffles.
fn batch_indices(rng: &mut Rng, rows: u32, actor: u32) -> Vec<[u8; 4]> {
    let mut draws = Vec::with_capacity(actor as usize + CRITIC_EPOCHS as usize * rows as usize);
    draws.extend((0..actor).map(|_| rng.below(rows).to_le_bytes()));
    for _ in 0..CRITIC_EPOCHS {
        let start = draws.len();
        draws.extend((0..rows).map(u32::to_le_bytes));
        for j in (1..rows).rev() {
            draws.swap(start + j as usize, start + rng.below(j + 1) as usize);
        }
    }
    draws
}

impl Fit<'_> {
    pub(super) fn update(&self, driver: &CudaDriver, it: u32, rng: &mut Rng) -> Result<()> {
        let count = self.actor.batch * self.actor.steps;
        let draws = batch_indices(rng, self.rows, count);
        let (actor, critic) = draws.split_at(count as usize);
        driver.copy_bytes_h2d(self.actor.draws, actor.as_flattened())?;
        driver.copy_bytes_h2d(self.critic.draws, critic.as_flattened())?;
        for (opt, lr) in [(&self.actor, 0.0018), (&self.critic, 0.0002)] {
            let rates = learning_rates(it, opt.steps, lr);
            driver.copy_h2d(opt.schedule, &rates)?;
        }
        driver.copy_h2d(
            self.decay,
            &[((1. + it as f32) / (10. + it as f32)).min(0.999)],
        )?;
        enqueue(&self.project)?;
        enqueue(&self.prepare)?;
        for _ in 0..self.actor.steps {
            enqueue(&self.policy)?;
        }
        for _ in 0..self.critic.steps {
            enqueue(&self.value)?;
        }
        enqueue(&self.finish)
    }

    pub(super) fn report(&self, driver: &CudaDriver) -> Result<(u32, f32, f32)> {
        let mut bytes = [0; PROJECTION];
        driver.copy_bytes_d2h(&mut bytes, self.summary)?;
        let u = |i: usize| u32::from_le_bytes(bytes[i * 4..i * 4 + 4].try_into().unwrap());
        if u(4) != 0 || u(0) == 0 {
            return Err(
                format!("action projection failed, {} active, error {}", u(0), u(4)).into(),
            );
        }
        let mut loss = [0f32; 2];
        driver.copy_d2h(&mut loss[..1], self.actor.total)?;
        driver.copy_d2h(&mut loss[1..], self.critic.total)?;
        Ok((u(0), loss[0], loss[1]))
    }
}

#[cfg(test)]
mod tests {
    use super::{BLOCK, CRITIC_EPOCHS, OBS_WIDTH, Rng, WARP, batch_indices, chain_grid};

    #[test]
    fn actor_draws_precede_independent_critic_permutations() {
        let (rows, count) = (64, 113);
        let mut rng = Rng::seeded(47);
        let mut reference = Rng::seeded(47);
        let draws = batch_indices(&mut rng, rows, count);
        let (actor, critic) = draws.split_at(count as usize);
        for bytes in actor {
            assert_eq!(*bytes, reference.below(rows).to_le_bytes());
        }
        assert_eq!(critic.len(), (rows * CRITIC_EPOCHS) as usize);
        for epoch in critic.chunks_exact(rows as usize) {
            let mut expected: Vec<_> = (0..rows).collect();
            for end in (2..=rows).rev() {
                expected.swap((end - 1) as usize, reference.below(end) as usize);
            }
            assert!(epoch.iter().map(|b| u32::from_le_bytes(*b)).eq(expected));
        }
        assert_eq!(rng.next(), reference.next());
    }

    #[test]
    fn coalesced_chains_cover_every_lane_and_fit_the_old_gather() {
        assert!(chain_grid(2 * BLOCK - 1).is_none());
        let [x, y, z] = chain_grid(2 * BLOCK).unwrap();
        assert_eq!(z, 1);
        let mut seen = vec![0u8; (OBS_WIDTH * BLOCK) as usize];
        for id in 0..x * y * BLOCK {
            let block = id / BLOCK;
            let thread = id % BLOCK;
            let col = (block % x) * WARP + thread % WARP;
            let lane = (block / x) * (BLOCK / WARP) + thread / WARP;
            if col < OBS_WIDTH {
                assert!(lane < BLOCK);
                seen[(col * BLOCK + lane) as usize] += 1;
            }
        }
        assert!(seen.into_iter().all(|v| v == 1));
    }
}
