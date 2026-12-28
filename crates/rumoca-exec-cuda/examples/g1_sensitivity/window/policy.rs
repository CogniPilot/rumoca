// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Closed-loop policy and critic scheduling for a recorded window. The projection
//! into action targets consumes the raw gradient, before per-time-step clipping.

use super::{
    CREDIT, CRITIC, FRAMES, NU, Pass, Pool, Result, SENSOR, SNAP, Window, compare, read,
    verify_layout,
};
use crate::action_targets::graph::PROJECTION;
use crate::actor_regression::{
    blas::Blas,
    graph::{BLOCK, Plan},
    network::Network,
    rollout::{Dense, schedule::Schedule},
};
use rumoca_exec_cuda::{
    CUdeviceptr as Ptr, CUmodule, CudaDriver,
    CudaKernelArgument::{Address as A, Float32 as F, Unsigned as U},
};
use std::{fs::File, io::Read, path::Path};

const GOAL: u32 = 8;
const FIT_STATE: usize = 24;

pub(super) struct Policy {
    pub(super) fit: CUmodule,
    pub(super) target: CUmodule,
    pub(super) blas: Blas,
    state: Ptr,
    projection: Ptr,
    pub(super) actor: Dense,
    pub(super) critic: Dense,
    pub(super) noise: Ptr,
    pub(super) nominal: Ptr,
    pub(super) norm: Ptr,
    scale: Ptr,
    slope: Ptr,
    raw: Ptr,
    bound: f32,
    pub(super) value: Ptr,
    pub(super) restart_value: Ptr,
    boundary_value: Ptr,
    remat_output: Ptr,
    pub(super) critic_bar: Ptr,
    pub(super) sensor_bar: Ptr,
    lengths: Ptr,
    clipped: Ptr,
}

impl Policy {
    pub(super) fn new(
        pool: &mut Pool<'_>,
        h: usize,
        dir: &Path,
        fit: CUmodule,
        target: CUmodule,
        library: &Path,
        schedule: &Schedule,
    ) -> Result<Self> {
        let n = u32::try_from(pool.worlds())?;
        verify_layout(pool.driver(), fit, "rmc_policy_layout", &[7, 2, FIT_STATE])?;
        verify_layout(
            pool.driver(),
            target,
            "rmc_projection_layout",
            &[1, NU, PROJECTION],
        )?;
        let state = pool.bytes(FIT_STATE)?;
        let actor = Dense::new(
            Network::new(
                &[8, 2048, 1024, 512, 256, 32],
                &[962, 2048, 1024, 512, 256, 29],
            )?,
            n,
            state,
            schedule,
            |bytes| pool.bytes(bytes),
        )?;
        let critic = Dense::new(
            Network::value(&[170, 256, 128, 1])?,
            n,
            state,
            schedule,
            |bytes| pool.bytes(bytes),
        )?;
        let [goals, _, history, actions] = actor.dimensions();
        if (goals, history as usize, actions as usize) != (GOAL, FRAMES * SENSOR, NU)
            || critic.dimensions() != [0, 0, CRITIC as u32, 1]
        {
            return Err("incompatible policy observations".into());
        }
        let bound = read(dir, "bound", 1)?[0];
        if !bound.is_finite() || bound <= 0.0 {
            return Err("invalid value bound".into());
        }
        let policy = Self {
            fit,
            target,
            // The recorded trainer uses the library's default split reduction.
            // Forcing FP32 partials changes BF16 actions even with identical inputs.
            blas: Blas::open(pool.driver(), library, false)?,
            state,
            projection: pool.bytes(PROJECTION)?,
            actor,
            critic,
            noise: pool.rows(4 * h * NU)?,
            nominal: pool.rows(4 * h * NU)?,
            norm: pool.bytes(8 * CRITIC)?,
            scale: pool.rows(4 * CRITIC)?,
            slope: pool.rows(4)?,
            raw: pool.rows(4)?,
            value: pool.rows(4)?,
            restart_value: pool.rows(4)?,
            boundary_value: pool.rows(4)?,
            remat_output: pool.rows(4 * NU)?,
            bound,
            critic_bar: pool.rows(4 * CRITIC)?,
            sensor_bar: pool.rows(4 * SENSOR * h)?,
            lengths: pool.rows(4)?,
            clipped: pool.rows(4 * NU)?,
        };
        policy.load(pool.driver(), dir, n as usize * h)?;
        Ok(policy)
    }

    fn load(&self, driver: &CudaDriver, dir: &Path, rows: usize) -> Result<()> {
        for (name, net) in [
            ("actor_weights", &self.actor),
            ("critic_weights", &self.critic),
        ] {
            driver.copy_h2d(net.params, &read(dir, name, net.count())?)?;
        }
        driver.copy_h2d(self.noise, &read(dir, "noise", rows * NU)?)?;
        driver.copy_h2d(self.norm, &Self::initial_norm())?;
        Ok(())
    }

    pub(super) fn initial_norm() -> [f32; 2 * CRITIC] {
        let mut init = [0f32; 2 * CRITIC];
        init[CRITIC..].fill(1.);
        init
    }

    pub(super) fn begin(&self, plan: &mut Plan<'_>, w: &Window<'_>) -> Result<()> {
        let rows = u32::try_from(w.pool.worlds())?;
        let elements = rows * u32::try_from(w.stages.len() * SENSOR)?;
        plan.map(
            "fit_init_window",
            elements,
            vec![A(self.state), A(self.sensor_bar), U(elements)],
        )?;
        self.actor.pack(plan)?;
        self.critic.pack(plan)?;
        self.estimate(
            plan,
            w.restart_obs,
            CRITIC as u32,
            rows,
            self.restart_value,
            true,
        )
    }

    fn estimate(
        &self,
        plan: &mut Plan<'_>,
        obs: Ptr,
        stride: u32,
        n: u32,
        value: Ptr,
        remat: bool,
    ) -> Result<()> {
        plan.map(
            "fit_normalize",
            n * CRITIC as u32,
            vec![
                A(obs),
                A(self.norm),
                A(self.critic.input()),
                A(self.scale),
                F(1e-5),
                F(10.),
                U(n),
                U(CRITIC as u32),
                U(stride),
                A(self.state),
                U(self.critic.input_bytes()),
            ],
        )?;
        self.critic.forward(plan, self.raw, remat)?;
        plan.map(
            "fit_bound",
            n,
            vec![
                A(self.raw),
                F(self.bound),
                A(value),
                A(self.slope),
                U(n),
                A(self.state),
            ],
        )
    }

    pub(super) fn value(&self, plan: &mut Plan<'_>, frame: Ptr, n: u32, last: bool) -> Result<Ptr> {
        self.estimate(plan, frame + 4 * 26, 360, n, self.value, false)?;
        if last && n == 1 {
            self.estimate(plan, frame + 4 * 26, 360, n, self.boundary_value, true)?;
            Ok(self.boundary_value)
        } else {
            Ok(self.value)
        }
    }

    pub(super) fn act(
        &self,
        plan: &mut Plan<'_>,
        w: &Window<'_>,
        t: usize,
        n: u32,
        pass: Pass,
        remat: bool,
    ) -> Result<()> {
        let [goals, latent, history, actions] = self.actor.dimensions();
        let (frames, commands) = if remat || pass == Pass::Collect {
            (0, 0)
        } else {
            w.learner.as_ref().map_or((0, 0), |l| l.observations())
        };
        let age = w.last(w.states, SNAP, t)? + 4 * 209;
        let inputs = vec![
            A(w.last(w.pre, CRITIC, t)? + 4 * SENSOR as u64),
            A(w.states + 4 * 211),
            A(age),
            A(self.actor.input()),
            A(self.actor.decoder_input()),
            U(t as u32),
            U(n),
            U(history),
            U(SNAP as u32),
            U(FRAMES as u32),
            U(SENSOR as u32),
            U(latent),
            U(CRITIC as u32),
            U(goals),
            A(self.state),
            A(frames),
            A(commands),
            A(if pass == Pass::Frozen { 0 } else { w.hist }),
        ];
        plan.map("fit_policy_inputs", n * history, inputs)?;
        let (nominal, destination) = if remat {
            self.actor.forward(plan, self.remat_output, true)?;
            if !self.actor.replay_changes_inputs() {
                return Ok(());
            }
            // Keep recorded actions intact for fitting. Only the motor's
            // input to the reverse sweep sees the recomputed policy.
            (self.remat_output, w.stages[t].action_slot()?)
        } else {
            let nominal = w.last(self.nominal, NU, t)?;
            self.actor.record(plan, nominal, t)?;
            (nominal, w.last(w.actions, NU, t)?)
        };
        plan.map(
            "fit_explore",
            n * actions,
            vec![
                A(nominal),
                A(w.last(self.noise, NU, t)?),
                F(if pass == Pass::Collect { 0.1 } else { 0.05 }),
                A(destination),
                U(n * actions),
                A(self.state),
            ],
        )
    }

    pub(super) fn bootstrap(
        &self,
        plan: &mut Plan<'_>,
        w: &Window<'_>,
        t: usize,
        n: u32,
        pass: Pass,
    ) -> Result<()> {
        if self.actor.replay_changes_inputs() {
            self.act(plan, w, t, n, pass, true)?;
        }
        let obs = w.last(w.critic, CRITIC, t)?;
        self.estimate(plan, obs, CRITIC as u32, n, self.value, true)?;
        let seed = w.last(w.credit, CREDIT, t)? + 4 * 4;
        self.critic
            .backward(plan, seed, CREDIT as u32, self.slope)?;
        let size = n * CRITIC as u32;
        plan.map(
            "fit_sensitivity",
            size,
            vec![
                A(0),
                A(self.critic.input_bar),
                A(self.scale),
                A(0),
                A(self.critic_bar),
                U(size),
                U(1),
                A(self.state),
                U(self.critic.bar_bytes()),
                U(0),
            ],
        )
    }

    fn clip(&self, driver: &CudaDriver, plan: &mut Plan<'_>, gradient: Ptr, n: u32) -> Result<()> {
        for (name, blocks, args) in [
            (
                "target_lengths",
                n.div_ceil(BLOCK),
                vec![A(gradient), A(self.lengths), U(n), A(self.projection)],
            ),
            (
                "target_middle",
                2,
                vec![A(self.lengths), U(n), A(self.projection)],
            ),
            ("target_limit", 1, vec![A(self.projection), F(3.)]),
            (
                "target_clip",
                n.div_ceil(BLOCK),
                vec![
                    A(gradient),
                    A(self.lengths),
                    A(self.projection),
                    A(self.clipped),
                    A(self.state + FIT_STATE as u64 - 4),
                    U(n),
                ],
            ),
        ] {
            let threads = if name == "target_limit" { 1 } else { BLOCK };
            plan.kernel(
                driver.get_function(self.target, name)?,
                [blocks, 1, 1],
                [threads, 1, 1],
                0,
                args,
            );
        }
        Ok(())
    }

    pub(super) fn back(
        &self,
        plan: &mut Plan<'_>,
        w: &Window<'_>,
        t: usize,
        n: u32,
        pass: Pass,
    ) -> Result<()> {
        if !self.actor.replay_changes_inputs() && !self.actor.retained(t) {
            self.act(plan, w, t, n, pass, true)?;
        }
        self.clip(w.pool.driver(), plan, w.last(w.gradient, NU, t)?, n)?;
        self.actor.backward_at(plan, self.clipped, 1, 0, t)?;
        let [_, latent, history, _] = self.actor.dimensions();
        plan.map(
            "fit_history_bar",
            n * history,
            vec![
                A(self.actor.input_bar),
                A(w.last(w.states, SNAP, t)? + 4 * 209),
                A(self.sensor_bar),
                U(t as u32),
                U(n),
                U(history),
                U(SNAP as u32),
                U(FRAMES as u32),
                U(SENSOR as u32),
                U(latent),
                A(self.state),
                U(self.actor.bar_bytes()),
            ],
        )
    }

    fn compare_layers(&self, w: &Window<'_>, dir: &Path) -> Result<bool> {
        let path = dir.join("layers.bin");
        if !path.try_exists()? {
            return Ok(true);
        }
        // Reverse rematerialization finishes at time zero. All packed inputs
        // are still resident and independent of the adjoint scratch.
        let mut source = File::open(&path)?;
        let mut matched = true;
        for (i, (address, count)) in self.actor.packed_inputs().enumerate() {
            let mut actual = vec![0u8; 2 * count];
            let mut expected = vec![0u8; 2 * count];
            source.read_exact(&mut expected)?;
            w.pool.driver().copy_bytes_d2h(&mut actual, address)?;
            matched &= compare_packed(i, count, &actual, &expected);
        }
        if source.read(&mut [0u8])? != 0 {
            return Err("layer trace needs a dense BF16 execution".into());
        }
        Ok(matched)
    }

    pub(super) fn status(&self, w: &Window<'_>) -> Result<()> {
        let mut flags = [0u8; FIT_STATE];
        w.pool.driver().copy_bytes_d2h(&mut flags, self.state)?;
        if flags[FIT_STATE - 4..] != [0; 4] {
            return Err(format!("policy operator failed {flags:?}").into());
        }
        Ok(())
    }

    pub(super) fn check(&self, w: &Window<'_>, dir: &Path) -> Result<bool> {
        self.status(w)?;
        let h = w.stages.len();
        let mut ok = compare(
            dir,
            "pre",
            &w.fetch(w.pre, h * CRITIC)?,
            CRITIC,
            &[("observation", CRITIC)],
        )?;
        ok &= self.compare_layers(w, dir)?;
        for (name, address) in [("policy", self.nominal), ("action", w.actions)] {
            ok &= compare(dir, name, &w.fetch(address, h * NU)?, NU, &[("joint", NU)])?;
        }
        Ok(ok)
    }
}

fn compare_packed(i: usize, count: usize, actual: &[u8], expected: &[u8]) -> bool {
    let mut first = None;
    let mut changed = 0;
    for (j, (a, b)) in actual
        .as_chunks::<2>()
        .0
        .iter()
        .zip(expected.as_chunks::<2>().0)
        .enumerate()
    {
        if a != b {
            let decode = |x| f32::from_bits(u32::from(u16::from_le_bytes(x)) << 16);
            first.get_or_insert((j, decode(*a), decode(*b)));
            changed += 1;
        }
    }
    println!("Policy input {i} changed={changed}/{count}, first={first:?}");

    changed == 0
}
