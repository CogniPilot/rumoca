// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
//! Evaluation on both sides of the critic update, with the same frozen
//! inputs and targets as the learner. Both passes cover the first epoch's
//! checked permutation. They reuse the minibatch allocation.

use super::{Learner, MINIBATCHES, Plan, Pool, Ptr, Result};
use crate::actor_regression::storage::Objective;
use rumoca_exec_cuda::CudaKernelArgument::{Address as A, Unsigned as U};

pub(super) struct Quality {
    pub(super) metrics: Ptr,
    total: Ptr,
    partials: Ptr,
    blocks: u32,
}

impl Quality {
    pub(super) fn new(pool: &mut Pool<'_>, batch: u32) -> Result<Self> {
        let blocks = batch.div_ceil(256).clamp(1, 64);
        Ok(Self {
            metrics: pool.bytes(4 * 4)?,
            total: pool.bytes(4)?,
            partials: pool.bytes(8 * (blocks * MINIBATCHES) as usize)?,
            blocks,
        })
    }
}

impl Learner {
    pub(super) fn score(&self, plan: &mut Plan<'_>, after: bool) -> Result<()> {
        let critic = &self.critic;
        let quality = &self.quality;
        let batch = critic.schedule.batch;
        let rows = self.projection.rows;
        if !after {
            plan.grid(
                "fit_target_total",
                [1, 1, 1],
                vec![A(critic.data.targets), U(rows), A(quality.total)],
            )?;
        }
        for j in 0..MINIBATCHES {
            let ids = critic.data.ids + 4 * u64::from(j * batch);
            let partial = quality.partials + 8 * u64::from(j * quality.blocks);
            critic.data.gather(plan, &self.head.network, critic, ids)?;
            self.head.predict(plan, critic)?;
            plan.grid(
                "fit_quality_parts",
                [quality.blocks, 1, 1],
                vec![
                    A(critic.prediction),
                    A(critic.data.targets),
                    A(quality.total),
                    A(ids),
                    U(batch),
                    U(rows),
                    A(partial),
                    A(critic.state),
                ],
            )?;
        }
        plan.grid(
            "fit_quality",
            [1, 1, 1],
            vec![
                A(quality.partials),
                U(quality.blocks * MINIBATCHES),
                U(rows),
                A(quality.metrics + 4 * u64::from(after)),
                A(critic.state),
            ],
        )
    }
}
