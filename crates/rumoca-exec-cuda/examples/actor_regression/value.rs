// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{
    Ptr, Result,
    graph::Plan,
    network::Network,
    storage::{Objective, Storage},
};
use rumoca_exec_cuda::CudaKernelArgument::{Address as A, Unsigned as U};

/// Value targets are computed once per rollout. Minibatches sample the
/// frozen observations without mirroring or re-running the actor.
pub(crate) struct Value {
    pub(crate) features: Ptr,
    pub(crate) ids: Ptr,
    pub(crate) rates: Ptr,
    pub(crate) completed: Ptr,
    pub(crate) targets: Ptr,
}

impl Objective for Value {
    const MIRROR: bool = false;
    const BETA2: f32 = 0.999;
    const ELEMENT_LIMIT: f32 = 0.;
    fn schedule(&self) -> [Ptr; 3] {
        [self.ids, self.rates, self.completed]
    }

    fn gather(&self, plan: &mut Plan<'_>, n: &Network, b: &Storage<Self>, ids: Ptr) -> Result<()> {
        let rows = b.schedule.batch;
        if n.actions != 1 || n.decoder != 0 || n.goals != 0 {
            return Err("value fitting requires a single scalar head".into());
        }
        plan.map(
            "fit_pick",
            rows * n.history,
            vec![
                A(self.features),
                A(ids),
                A(b.tape[0].input),
                U(rows),
                U(n.history),
            ],
        )
    }

    fn loss(&self, plan: &mut Plan<'_>, _: &Network, b: &Storage<Self>, ids: Ptr) -> Result<()> {
        let rows = b.schedule.batch;
        plan.map(
            "fit_value",
            rows,
            vec![
                A(b.prediction),
                A(self.targets),
                A(ids),
                U(rows),
                A(b.loss),
                A(b.seed),
                A(b.state),
            ],
        )
    }
}
