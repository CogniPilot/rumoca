// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the checked actor operators to a forward and reverse dense sweep.

use super::{
    Ptr, Result,
    blas::{Blas, Matrix},
    graph::{BLOCK, Forward, Plan},
    network::{Layer, Network},
    precision::ActivationPlan,
    storage::{BIAS_TILES, Batch, Objective, Storage, TILES},
};
use rumoca_exec_cuda::{
    CUmodule, CudaDriver, CudaGraph,
    CudaKernelArgument::{Address as A, Float32 as F, Unsigned as U},
};

const BETA1: f32 = 0.9;
const CONSISTENCY: f32 = 0.1;
const EPS: f32 = 1e-8;
const NORM_LIMIT: f32 = 1.;

fn fp32(base: Ptr, index: u32) -> Ptr {
    base + 4 * u64::from(index)
}

fn bf16(base: Ptr, index: u32) -> Ptr {
    base + 2 * u64::from(index)
}

impl Objective for Batch {
    const MIRROR: bool = true;
    const BETA2: f32 = 0.95;
    const ELEMENT_LIMIT: f32 = 0.1;
    fn schedule(&self) -> [Ptr; 3] {
        [self.ids, self.rates, self.completed]
    }
    fn gather(&self, plan: &mut Plan<'_>, n: &Network, b: &Storage<Self>, ids: Ptr) -> Result<()> {
        let rows = b.schedule.batch;
        let d = self;
        plan.grid(
            "fit_counts",
            [1, 1, 1],
            vec![A(ids), A(d.weight), A(d.paired), U(rows), A(b.state)],
        )?;
        for (features, width, offset, dst) in [
            (&d.goals, n.goals, 0, b.tape[0].input),
            (&d.history, n.history, n.latent, b.tape[n.decoder].input),
        ] {
            plan.map(
                "fit_gather",
                rows * width,
                vec![
                    A(features.pool),
                    A(ids),
                    A(features.map),
                    A(dst),
                    U(rows),
                    U(width),
                    U(offset),
                ],
            )?;
        }
        Ok(())
    }
    fn loss(&self, plan: &mut Plan<'_>, n: &Network, b: &Storage<Self>, ids: Ptr) -> Result<()> {
        let d = self;
        plan.map(
            "fit_loss",
            b.schedule.batch * n.actions,
            vec![
                A(b.prediction),
                A(d.target),
                A(d.scale),
                A(ids),
                A(d.weight),
                A(d.paired),
                A(d.mirror),
                A(b.loss),
                A(b.seed),
                U(b.schedule.batch),
                U(n.actions),
                F(CONSISTENCY),
                A(b.state),
            ],
        )
    }
}

struct Pass<'a, D> {
    net: &'a Network,
    store: &'a Storage<D>,
    batch: u32,
    rows: u32,
}

impl<D: Objective> Pass<'_, D> {
    fn reverse(&self, plan: &mut Plan<'_>, index: usize, l: Layer) -> Result<()> {
        let b = self.store;
        let n = self.batch;
        let t = &b.tape[index];
        let seed = if index + 1 == self.net.layers.len() {
            b.seed
        } else {
            0
        };
        let tiles = BIAS_TILES.min((self.rows).div_ceil(8));
        plan.grid(
            "fit_pull_saved",
            [l.outputs.div_ceil(32), tiles, 1],
            vec![
                A(b.product),
                A(t.slope),
                A(seed),
                A(b.delta),
                A(b.partial),
                U(self.rows),
                U(l.outputs),
                U(if b.schedule.full_adjoint {
                    l.stride
                } else {
                    l.outputs
                }),
                A(t.product),
                A(fp32(b.params, l.start + l.weights())),
                U(l.activation as u32),
                A(b.state),
            ],
        )?;

        // Round each branch gradient at the original BF16 product boundary.
        // Fuse the two contributions only after they are lifted to FP32.
        for (rows, dst) in [(0, b.grad_a), (n, b.grad_b)]
            .into_iter()
            .take(1 + usize::from(D::MIRROR))
        {
            plan.product(
                Matrix::new(bf16(t.input, rows * l.inputs), n, l.inputs).transpose(),
                Matrix::new(bf16(b.delta, rows * l.outputs), n, l.outputs),
                Matrix::new(dst, l.inputs, l.outputs),
            );
        }
        plan.map(
            "fit_parameter_gradient",
            l.weights() + l.outputs,
            vec![
                A(b.grad_a),
                A(b.grad_b),
                A(b.partial),
                A(fp32(b.grad, l.start)),
                U(l.weights()),
                U(l.outputs),
                U(tiles),
            ],
        )?;
        let columns = self.net.adjoint_columns(index, b.schedule.full_adjoint);
        if columns > 0 {
            plan.product(
                Matrix::new(b.delta, self.rows, l.outputs),
                Matrix::new(bf16(b.packed, l.start), columns, l.outputs).transpose(),
                Matrix::new(b.product, self.rows, columns),
            );
        }
        Ok(())
    }

    fn update(&self, plan: &mut Plan<'_>, index: u32) -> Result<()> {
        let b = self.store;
        let [_, rates, completed] = b.data.schedule();
        let size = self.net.parameters;
        let cells = self.batch * self.net.actions;
        let tiles = TILES.min(size.max(cells).div_ceil(BLOCK));
        plan.grid(
            "fit_sum",
            [tiles, 1, 1],
            vec![A(b.loss), A(b.grad), A(b.partial), U(cells), U(size)],
        )?;
        plan.grid(
            "fit_summary_at",
            [1, 1, 1],
            vec![
                A(b.partial),
                A(fp32(b.losses, index)),
                A(b.state),
                U(tiles),
                U(index + 1),
                A(completed),
                F(BETA1),
                F(D::BETA2),
            ],
        )?;
        plan.map(
            "fit_advance_at",
            size,
            vec![
                A(b.grad),
                A(b.params),
                A(b.first),
                A(b.second),
                A(b.state),
                U(size),
                A(fp32(rates, index)),
                F(BETA1),
                F(D::BETA2),
                F(EPS),
                F(NORM_LIMIT),
                F(D::ELEMENT_LIMIT),
            ],
        )
    }
}

pub(crate) fn build<'d>(
    driver: &'d CudaDriver,
    module: CUmodule,
    blas: &Blas,
    net: &Network,
    store: &Storage,
    steps: u32,
) -> Result<CudaGraph<'d>> {
    plan(driver, module, net, store, steps)?.capture(blas)
}

pub(super) fn plan<'d>(
    driver: &'d CudaDriver,
    module: CUmodule,
    n: &Network,
    b: &Storage,
    steps: u32,
) -> Result<Plan<'d>> {
    plan_with(driver, module, n, b, steps, |plan| {
        plan.map(
            "fit_cast",
            n.parameters,
            vec![A(b.params), A(b.packed), U(n.parameters)],
        )?;
        let rows = 2 * b.schedule.batch;
        for (i, l) in n.layers.iter().enumerate() {
            Forward {
                input: b.tape[i].input,
                params: b.params,
                packed: b.packed,
                product: b.tape[i].product,
                next: b.tape.get(i + 1).map(|t| t.input),
                slope: b.tape[i].slope,
                prediction: b.prediction,
                state: b.state,
            }
            .forward(plan, *l, rows, ActivationPlan::REGRESSION)?;
        }

        Ok(())
    })
}

pub(crate) fn plan_with<'d, D: Objective>(
    driver: &'d CudaDriver,
    module: CUmodule,
    net: &Network,
    store: &Storage<D>,
    steps: u32,
    predict: impl Fn(&mut Plan<'_>) -> Result<()>,
) -> Result<Plan<'d>> {
    if steps == 0 || steps > store.schedule.steps {
        return Err("regression schedule exceeds the allocated step count".into());
    }
    let pass = Pass {
        net,
        batch: store.schedule.batch,
        rows: store.schedule.batch * (1 + u32::from(D::MIRROR)),
        store,
    };
    let [samples, _, _] = store.data.schedule();
    let mut graph = Plan::new(driver, module);
    for index in 0..steps {
        let ids = samples + 4 * u64::from(index) * u64::from(pass.batch);
        store.data.gather(&mut graph, net, store, ids)?;
        predict(&mut graph)?;
        store.data.loss(&mut graph, net, store, ids)?;
        for (i, &l) in pass.net.layers.iter().enumerate().rev() {
            pass.reverse(&mut graph, i, l)?;
        }
        pass.update(&mut graph, index)?;
    }
    Ok(graph)
}
