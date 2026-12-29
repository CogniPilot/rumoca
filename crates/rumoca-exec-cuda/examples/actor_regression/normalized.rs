// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Shared normalized actor and value networks. Both the full input pullback and
//! parameter fitting replay the same hidden maps, including the latent splice.

mod optimizer;

use super::{
    Ptr, Result,
    blas::{Matrix, Storage},
    graph::Plan,
    network::{Activation, Layer, Network},
};
use crate::g1_plant::Pool;
pub(crate) use optimizer::Optimizer;
use rumoca_exec_cuda::CudaKernelArgument::{Address as A, Float32 as F, Unsigned as U};

fn offset(p: Ptr, i: u32) -> Ptr {
    p + 4 * u64::from(i)
}
fn hidden(l: Layer) -> bool {
    l.activation == Activation::Elu
}
fn channels(l: Layer) -> u32 {
    l.outputs * if hidden(l) { 3 } else { 1 }
}

pub(crate) struct Weights {
    network: Network,
    pub(crate) values: Ptr,
    pub(crate) average: Ptr,
    pub(crate) packed: Ptr,
    pub(crate) state: Ptr,
}

fn truncated_normal(draw: &mut impl FnMut() -> f32, std: f32) -> f32 {
    loop {
        let x = draw();
        if x.abs() <= 2.0 {
            return x * std;
        }
    }
}

impl Weights {
    pub(crate) fn new(
        pool: &mut Pool<'_>,
        mut network: Network,
        mut draw: impl FnMut() -> f32,
    ) -> Result<Self> {
        let mut size = 0u32;
        for l in &mut network.layers {
            l.start = size;
            size = size
                .checked_add(l.weights())
                .and_then(|s| s.checked_add(channels(*l)))
                .ok_or("normalized parameter overflow")?;
        }
        network.parameters = size;
        let mut initial = vec![0f32; size as usize];
        for (i, &l) in network.layers.iter().enumerate() {
            if l.activation == Activation::Linear {
                continue;
            }
            let first = i == 0 || i == network.decoder;
            let std = ((if first { 2.0 } else { 1.0 }) / l.inputs as f32).sqrt() / 0.8796257;
            let start = l.start as usize;
            let end = start + l.weights() as usize;
            for x in &mut initial[start..end] {
                *x = truncated_normal(&mut draw, std);
            }
            if hidden(l) {
                initial[end + l.outputs as usize..end + 2 * l.outputs as usize].fill(1.);
            }
        }
        let values = pool.bytes(4 * size as usize)?;
        let average = pool.bytes(4 * size as usize)?;
        let state = pool.bytes(24)?;
        pool.driver().copy_h2d(values, &initial)?;
        pool.driver().copy_h2d(average, &initial)?;
        pool.driver().copy_bytes_h2d(state, &[0; 24])?;
        Ok(Self {
            network,
            values,
            average,
            packed: pool.bytes(2 * size as usize)?,
            state,
        })
    }

    pub(crate) fn len(&self) -> u32 {
        self.network.parameters
    }
    pub(crate) fn pack(&self, p: &mut Plan<'_>, avg: bool) -> Result<()> {
        p.map(
            "fit_cast",
            self.len(),
            vec![
                A(if avg { self.average } else { self.values }),
                A(self.packed),
                U(self.len()),
            ],
        )
    }
    pub(crate) fn update_average(&self, p: &mut Plan<'_>, decay: Ptr) -> Result<()> {
        p.map(
            "fit_average",
            self.len(),
            vec![
                A(self.values),
                A(self.average),
                F(0.),
                U(self.len()),
                A(self.state),
                A(decay),
            ],
        )
    }
}

struct Saved {
    input: Ptr,
    z: Ptr,
    slope: Ptr,
    stats: Ptr,
}

struct Products {
    clock: Ptr,
    steps: u32,
    layers: Vec<Ptr>,
}

pub(crate) struct Pass {
    products: Option<Products>,
    pub(crate) rows: u32,
    pub(crate) input: Ptr,
    pub(crate) history: Ptr,
    pub(crate) prediction: Ptr,
    pub(crate) seed: Ptr,
    pub(crate) input_bar: Ptr,
    pub(crate) history_bar: Ptr,
    layers: Vec<Saved>,
    product: Ptr,
    dx: Ptr,
    dy: Ptr,
    packed: Ptr,
    partial: Ptr,
    weights_bar: Ptr,
}

impl Pass {
    pub(crate) fn new(pool: &mut Pool<'_>, w: &Weights, rows: u32) -> Result<Self> {
        let n = &w.network;
        n.check(rows, rows)?;
        let mut layers = Vec::new();
        let mut buf = |bytes: u32, width: u32| {
            pool.bytes((rows as usize) * (bytes as usize) * (width.max(1) as usize))
        };
        for &l in &n.layers {
            layers.push(Saved {
                input: buf(2, l.inputs)?,
                z: buf(4, l.outputs)?,
                slope: buf(4, l.outputs)?,
                stats: buf(4, 3)?,
            });
        }
        let widest = n.widest();
        let history = if n.decoder > 0 { n.history } else { 0 };
        Ok(Self {
            products: None,
            rows,
            input: layers[0].input,
            layers,
            history: buf(2, history)?,
            prediction: buf(4, n.actions)?,
            seed: buf(4, n.actions)?,
            input_bar: buf(2, n.layers[0].inputs)?,
            history_bar: buf(2, history)?,
            product: buf(2, widest)?,
            dx: buf(4, widest)?,
            dy: buf(4, widest)?,
            packed: buf(2, widest)?,
            partial: pool.bytes(4 * 3 * widest as usize * 128)?,
            weights_bar: pool
                .bytes(2 * n.layers.iter().map(|l| l.weights()).max().unwrap() as usize)?,
        })
    }

    /// A reverse input pass needs the nonlinearities' slopes. Cache the
    /// packed GEMM outputs that feed them while weights stay fixed over
    /// this window. The final linear prediction has no input-dependent slope.
    pub(crate) fn cache_products(
        &mut self,
        pool: &mut Pool<'_>,
        w: &Weights,
        clock: Ptr,
        steps: u32,
    ) -> Result<()> {
        let layers = w
            .network
            .layers
            .iter()
            .map(|layer| {
                if layer.activation == Activation::Linear {
                    return Ok(0);
                }
                let size = (self.rows as usize)
                    .checked_mul(layer.outputs as usize)
                    .and_then(|n| n.checked_mul(steps as usize))
                    .and_then(|n| n.checked_mul(2))
                    .ok_or("product checkpoint overflow")?;
                pool.bytes(size)
            })
            .collect::<Result<Vec<_>>>()?;
        self.products = Some(Products {
            clock,
            steps,
            layers,
        });
        Ok(())
    }

    pub(crate) fn predict(&self, p: &mut Plan<'_>, w: &Weights, average: bool) -> Result<()> {
        self.apply(p, w, average, true)
    }

    pub(crate) fn forward(&self, p: &mut Plan<'_>, w: &Weights, average: bool) -> Result<()> {
        self.apply(p, w, average, false)
    }

    fn apply(&self, p: &mut Plan<'_>, w: &Weights, average: bool, rollout: bool) -> Result<()> {
        let predict = rollout && p.supports("fit_hidden_predict")?;
        let products = self.products.as_ref().filter(|_| !average);
        let restore = !rollout && products.is_some();
        let n = &w.network;
        let rows = self.rows;
        let values = if average { w.average } else { w.values };
        for (i, &l) in n.layers.iter().enumerate() {
            let s = &self.layers[i];
            let next = self.layers.get(i + 1).map_or(0, |a| a.input);
            if restore && l.activation == Activation::Linear {
                continue;
            }
            if !restore && i == n.decoder && n.decoder > 0 {
                let size = rows * n.history;
                p.map(
                    "fit_slice",
                    size,
                    vec![
                        A(self.history),
                        A(s.input),
                        U(size),
                        U(n.history),
                        U(n.latent),
                        U(0),
                    ],
                )?;
            }
            if !restore {
                p.product(
                    Matrix::new(s.input, rows, l.inputs),
                    Matrix::new(w.packed + 2 * u64::from(l.start), l.inputs, l.outputs),
                    Matrix::new(self.product, rows, l.outputs),
                );
            }
            if let Some(cache) = products
                && cache.layers[i] != 0
            {
                let count = rows * l.outputs;
                p.map(
                    "fit_product_checkpoint",
                    count,
                    vec![
                        A(self.product),
                        A(cache.layers[i]),
                        A(cache.clock),
                        U(cache.steps),
                        U(count),
                        U(restore.into()),
                        A(w.state),
                    ],
                )?;
            }
            let bias = offset(values, l.start + l.weights());
            let prediction = if next == 0 { self.prediction } else { 0 };
            let slope = if predict { 0 } else { s.slope };
            if hidden(l) && predict {
                p.grid(
                    "fit_hidden_predict",
                    [rows, 1, 1],
                    vec![A(self.product), A(bias), A(next), U(l.outputs), A(w.state)],
                )?;
            } else if hidden(l) {
                p.grid(
                    "fit_hidden",
                    [rows, 1, 1],
                    vec![
                        A(self.product),
                        A(bias),
                        A(next),
                        A(s.slope),
                        A(s.z),
                        A(s.stats),
                        U(l.outputs),
                        A(w.state),
                    ],
                )?;
            } else {
                p.map(
                    "fit_activate",
                    rows * l.outputs,
                    vec![
                        A(self.product),
                        A(bias),
                        A(next),
                        A(slope),
                        A(prediction),
                        U(rows),
                        U(l.outputs),
                        U(l.stride),
                        U(l.activation as u32),
                        A(w.state),
                    ],
                )?;
            }
        }
        Ok(())
    }

    fn pull_activation(
        &self,
        p: &mut Plan<'_>,
        w: &Weights,
        i: usize,
        seed: Ptr,
        input_only: bool,
    ) -> Result<()> {
        let s = &self.layers[i];
        let l = w.network.layers[i];
        let bias = l.start + l.weights();
        let mut args = vec![
            A(seed),
            A(s.slope),
            A(s.z),
            A(s.stats),
            A(offset(w.values, bias)),
            A(self.packed),
        ];
        // Limit the per-row scratch space to 16 KiB.
        if input_only && hidden(l) && l.outputs <= 4096 {
            args.extend([U(l.outputs), U(l.stride), A(w.state)]);
            return p.grid_shared("fit_hidden_input", [self.rows, 1, 1], 4 * l.outputs, args);
        }
        args.extend([
            A(self.dx),
            A(self.dy),
            U(l.outputs),
            U(l.stride),
            U(l.activation as u32),
            A(w.state),
        ]);
        p.grid("fit_hidden_pull", [self.rows, 1, 1], args)
    }

    pub(crate) fn reverse(
        &self,
        p: &mut Plan<'_>,
        w: &Weights,
        gradient: Option<Ptr>,
    ) -> Result<()> {
        let n = &w.network;
        let rows = self.rows;
        let mut seed = self.seed;
        let input_only = gradient.is_none() && p.supports("fit_hidden_input")?;
        for (i, &l) in n.layers.iter().enumerate().rev() {
            let s = &self.layers[i];
            let kind = l.activation as u32;
            let bias = l.start + l.weights();
            self.pull_activation(p, w, i, seed, input_only)?;
            let adj = Matrix::new(self.packed, rows, l.outputs);
            if let Some(g) = gradient {
                let tiles = rows.div_ceil(32).min(128);
                p.grid(
                    "fit_channel_pull",
                    [l.outputs.div_ceil(32), tiles, 1],
                    vec![
                        A(self.dx),
                        A(self.dy),
                        A(s.z),
                        A(self.partial),
                        U(rows),
                        U(l.outputs),
                        U(kind),
                    ],
                )?;
                p.map(
                    "fit_channel_sum",
                    channels(l),
                    vec![
                        A(self.partial),
                        A(offset(g, bias)),
                        U(channels(l)),
                        U(tiles),
                    ],
                )?;
                p.product(
                    Matrix::new(s.input, rows, l.inputs).transpose(),
                    adj,
                    Matrix::new(self.weights_bar, l.inputs, l.outputs),
                );
                p.map(
                    "fit_lift",
                    l.weights(),
                    vec![A(self.weights_bar), A(offset(g, l.start)), U(l.weights())],
                )?;
            }
            if i == 0 && gradient.is_some() {
                break;
            }
            seed = if i == 0 { self.input_bar } else { self.product };
            p.product(
                adj,
                Matrix::new(w.packed + 2 * u64::from(l.start), l.inputs, l.outputs).transpose(),
                Matrix::new(seed, rows, l.inputs),
            );
            if i == n.decoder && n.decoder > 0 && gradient.is_none() {
                let size = rows * n.history;
                p.map(
                    "fit_slice",
                    size,
                    vec![
                        A(seed),
                        A(self.history_bar),
                        U(size),
                        U(n.history),
                        U(n.latent),
                        U(1),
                    ],
                )?;
            }
        }
        Ok(())
    }
}
