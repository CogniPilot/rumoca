// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Time a frozen update, excluding initial conditions, graph construction and checks.

use super::{
    CRITIC, CUstream, CudaDriver, CudaGraph, Learner, Path, Policy, Pool, Ptr, Result, Window, read,
};
use rumoca_exec_cuda::CudaGraphStage;
use std::time::Instant;

pub(super) struct Initial {
    actor: Ptr,
    critic: Ptr,
    norm: Ptr,
}

impl Initial {
    pub(super) fn new(pool: &mut Pool<'_>, p: &Policy, dir: &Path) -> Result<Self> {
        let mut save = |values: &[f32]| -> Result<Ptr> {
            let buffer = pool.bytes(std::mem::size_of_val(values))?;
            pool.driver().copy_h2d(buffer, values)?;
            Ok(buffer)
        };
        let actor = save(&read(dir, "actor_weights", p.actor.count())?)?;
        let critic = save(&read(dir, "critic_weights", p.critic.count())?)?;
        let norm = save(&Policy::initial_norm())?;
        Ok(Self {
            actor,
            critic,
            norm,
        })
    }

    pub(super) fn graph<'d>(
        &self,
        driver: &'d CudaDriver,
        learner: &Learner,
        p: &Policy,
    ) -> Result<CudaGraph<'d>> {
        let copy = |source, destination, bytes| CudaGraphStage::Copy {
            source,
            destination,
            bytes,
            predecessors: &[],
        };
        let clear = |destination, bytes| CudaGraphStage::Fill {
            destination,
            byte: 0,
            bytes,
            predecessors: &[],
        };
        let a = &learner.actor;
        let c = &learner.critic;
        let actor = 4 * p.actor.count();
        let critic = 4 * p.critic.count();
        let stages = [
            copy(self.actor, a.params, actor),
            copy(self.actor, learner.average, actor),
            copy(self.critic, c.params, critic),
            copy(self.norm, p.norm, 8 * CRITIC),
            clear(a.first, actor),
            clear(a.second, actor),
            clear(c.first, critic),
            clear(c.second, critic),
            clear(a.state, 24),
            clear(c.state, 24),
            clear(learner.projection.state, 32),
        ];
        // SAFETY: the window owns all allocations. The writable ranges are
        // disjoint and none overlaps the immutable policy and norm backups.
        Ok(unsafe { driver.build_graph(&stages)? })
    }
}

impl Learner {
    pub(super) fn replay(
        &self,
        w: &Window<'_>,
        window: &CudaGraph<'_>,
        phases: &[CudaGraph<'_>],
        reset: &CudaGraph<'_>,
        repeats: u32,
    ) -> Result<()> {
        let stream = CUstream::null();
        let driver = w.pool.driver();
        for i in 0..repeats {
            // SAFETY: the window owns the modules, handles, stream and buffers.
            // The previous update is synchronized before restoring parameters.
            unsafe { reset.enqueue(stream)? };
            driver.stream_synchronize(stream)?;
            let start = Instant::now();
            // SAFETY: submit in dependency order and join before checking status.
            unsafe {
                window.enqueue(stream)?;
                for phase in phases {
                    phase.enqueue(stream)?;
                }
            }
            driver.stream_synchronize(stream)?;
            let elapsed = start.elapsed().as_nanos();
            w.status()?;
            self.status(driver)?;
            w.policy.as_ref().ok_or("missing policy")?.status(w)?;
            println!("repeat={i} elapsed_ns={elapsed}");
        }
        Ok(())
    }
}
