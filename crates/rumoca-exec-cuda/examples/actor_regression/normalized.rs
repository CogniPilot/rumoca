// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Shared normalized actor and value networks. Both the full input pullback and
//! parameter fitting replay the same hidden maps, including the latent splice.

#[cfg(test)]
mod device;
mod optimizer;
#[cfg(test)]
mod reduction;
mod retention;

use super::{
    Ptr, Result,
    blas::{Blas, Matrix, Storage},
    graph::{BLOCK, Plan},
    network::{Activation, Layer, Network},
    region::{Bound, Search},
};
use crate::g1_plant::Pool;
pub(crate) use optimizer::Optimizer;
use retention::{Access, Retention};
use rumoca_exec_cuda::CUmodule;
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

// One block follows each warp's row sequence in fit_channel_pull.
// Its three partials per column must fit the existing [rows, widest] dx.
fn channel_chains(rows: u32, width: u32, tiles: u32) -> Option<u32> {
    let blocks = tiles * 8;
    (width <= 8 * BLOCK && rows >= 3 * blocks).then_some(blocks)
}

/// Pad only the decoder's input cotangent, never a contraction dimension.
/// Both the weight's zero-filled channel tail and the output workspace
/// have to fit the aligned width.
fn splice_columns(l: Layer, widest: u32) -> u32 {
    let aligned = l.inputs.next_multiple_of(8);
    if aligned <= widest && aligned - l.inputs <= channels(l) / l.outputs {
        aligned
    } else {
        l.inputs
    }
}

fn aligned_splice(p: &Plan<'_>, n: &Network) -> Result<Option<u32>> {
    if n.decoder == 0 || !p.supports("fit_cast_splice")? {
        return Ok(None);
    }
    let l = n.layers[n.decoder];
    let columns = splice_columns(l, n.widest());
    Ok((columns > l.inputs).then_some(columns))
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
        let mut args = vec![
            A(if avg { self.average } else { self.values }),
            A(self.packed),
            U(self.len()),
        ];
        if let Some(columns) = aligned_splice(p, &self.network)? {
            let l = self.network.layers[self.network.decoder];
            args.extend([
                U(l.start + l.weights()),
                U((columns - l.inputs) * l.outputs),
            ]);
            return p.map("fit_cast_splice", self.len(), args);
        }
        p.map("fit_cast", self.len(), args)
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
    replay_blocks: Option<u32>,
    input: Ptr,
    z: Ptr,
    slope: Ptr,
    stats: Ptr,
    product: Ptr,
}

#[derive(Clone, Copy)]
struct Products {
    clock: Ptr,
    steps: u32,
}

impl Products {
    const CURRENT: Self = Self { clock: 0, steps: 1 };
}

pub(crate) struct Pass {
    retention: Retention,
    compact: bool,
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
    /// A frozen network needs input cotangents only. A clock retains the
    /// packed products over several steps with identical weights.
    pub(crate) fn frozen(
        pool: &mut Pool<'_>,
        w: &Weights,
        rows: u32,
        module: CUmodule,
        window: Option<(Ptr, u32)>,
        recompute_mask: u64,
    ) -> Result<Self> {
        let compact =
            w.compact_layers() && pool.driver().has_function(module, "fit_hidden_record")?;
        let retention = Retention::bind(w, window, recompute_mask, compact)?;
        Self::buffers(&w.network, rows, compact, retention, |bytes| {
            pool.bytes(bytes)
        })
    }

    pub(crate) fn allocate(
        w: &Weights,
        rows: u32,
        plan: &Plan<'_>,
        reserve: impl FnMut(usize) -> Result<Ptr>,
    ) -> Result<Self> {
        // Old modules retain the full-precision channel outputs. A recorded
        // minibatch must have every kernel needed to consume its products.
        let retain_products = plan.supports("fit_hidden_product_chains")?
            && plan.supports("fit_hidden_record")?
            && plan.supports("fit_channel_chains")?
            && plan.supports("fit_channel_sum")?;
        Self::storage(
            &w.network,
            rows,
            false,
            Retention::NONE,
            retain_products,
            reserve,
        )
    }

    fn buffers(
        n: &Network,
        rows: u32,
        compact: bool,
        retention: Retention,
        reserve: impl FnMut(usize) -> Result<Ptr>,
    ) -> Result<Self> {
        Self::storage(n, rows, compact, retention, false, reserve)
    }

    fn storage(
        n: &Network,
        rows: u32,
        compact: bool,
        retention: Retention,
        retain_products: bool,
        mut reserve: impl FnMut(usize) -> Result<Ptr>,
    ) -> Result<Self> {
        if retain_products && (compact || retention.window().is_some()) {
            return Err("fit product replay cannot share a frozen rollout pass".into());
        }
        n.check(rows, rows)?;
        let mut layers = Vec::new();
        let mut block = |bytes: u32, width: u32, ticks: u32| {
            let total = (rows as usize)
                .checked_mul(bytes as usize)
                .and_then(|b| b.checked_mul(width.max(1) as usize))
                .and_then(|b| b.checked_mul(ticks as usize))
                .ok_or("activation checkpoint overflow")?;
            reserve(total)
        };
        let widest = n.widest();
        // Each GEMM reads its input before the activation kernel overwrites
        // it. Only a parameter gradient needs the old input later.
        let shared = if compact { block(2, widest, 1)? } else { 0 };
        let mut pull_width = 1;
        for (i, &l) in n.layers.iter().enumerate() {
            let steps = retention.at(i).steps;
            let replay_blocks = if retain_products && hidden(l) {
                channel_chains(rows, l.outputs, rows.div_ceil(32).min(128))
            } else {
                None
            };
            let replay = (compact && hidden(l)) || replay_blocks.is_some();
            let keep =
                replay || (retention.window().is_some() && l.activation != Activation::Linear);
            if !replay {
                pull_width = pull_width.max(l.outputs);
            }
            layers.push(Saved {
                replay_blocks,
                input: if compact {
                    shared
                } else {
                    block(2, l.inputs, 1)?
                },
                z: if replay { 0 } else { block(4, l.outputs, 1)? },
                slope: if replay { 0 } else { block(4, l.outputs, 1)? },
                stats: block(4, 3, if replay { steps } else { 1 })?,
                product: if keep { block(2, l.outputs, steps)? } else { 0 },
            });
        }
        let mut buf = |bytes, width| block(bytes, width, 1);
        let history = if n.decoder > 0 { n.history } else { 0 };
        Ok(Self {
            retention,
            compact,
            rows,
            input: layers[0].input,
            layers,
            history: buf(2, history)?,
            prediction: buf(4, n.actions)?,
            seed: buf(4, n.actions)?,
            input_bar: buf(2, n.layers[0].inputs)?,
            history_bar: buf(2, history)?,
            product: buf(2, widest)?,
            dx: buf(4, if compact { pull_width } else { widest })?,
            dy: buf(4, if compact { pull_width } else { widest })?,
            packed: buf(2, widest)?,
            partial: if compact {
                0
            } else {
                reserve(4 * 3 * widest as usize * 128)?
            },
            weights_bar: if compact {
                0
            } else {
                reserve(2 * n.layers.iter().map(|l| l.weights()).max().unwrap() as usize)?
            },
        })
    }

    pub(crate) fn needs_inputs(&self, w: &Weights) -> bool {
        self.retention.needs_inputs(w.network.decoder)
    }

    pub(crate) fn predict(&self, p: &mut Plan<'_>, w: &Weights, average: bool) -> Result<()> {
        self.apply(p, w, average, true)
    }

    pub(crate) fn forward(&self, p: &mut Plan<'_>, w: &Weights, average: bool) -> Result<()> {
        self.apply(p, w, average, false)
    }

    fn hidden_record(
        &self,
        p: &mut Plan<'_>,
        w: &Weights,
        i: usize,
        product: Ptr,
        bias: Ptr,
        next: Ptr,
    ) -> Result<()> {
        let s = &self.layers[i];
        let window = self.retention.at(i);
        p.grid(
            "fit_hidden_record",
            [self.rows, 1, 1],
            vec![
                A(product),
                A(bias),
                A(next),
                A(s.product),
                A(s.stats),
                A(window.clock),
                U(window.steps),
                U(w.network.layers[i].outputs),
                A(w.state),
            ],
        )
    }

    fn hidden_replay(&self, p: &mut Plan<'_>, w: &Weights, i: usize, seed: Matrix) -> Result<()> {
        let s = &self.layers[i];
        let l = w.network.layers[i];
        let window = self.retention.at(i);
        p.grid(
            "fit_hidden_replay",
            [self.rows, 1, 1],
            vec![
                A(seed.data),
                A(s.product),
                A(s.stats),
                A(offset(w.values, l.start + l.weights())),
                A(self.packed),
                A(window.clock),
                U(window.steps),
                U(l.outputs),
                U(seed.cols),
                A(w.state),
            ],
        )
    }

    fn splice_history(&self, p: &mut Plan<'_>, n: &Network, input: Ptr) -> Result<()> {
        let size = self.rows * n.history;
        p.map(
            "fit_slice",
            size,
            vec![
                A(self.history),
                A(input),
                U(size),
                U(n.history),
                U(n.latent),
                U(0),
            ],
        )
    }

    fn checkpoint(
        &self,
        p: &mut Plan<'_>,
        w: &Weights,
        i: usize,
        cache: Products,
        restore: bool,
    ) -> Result<()> {
        let count = self.rows * w.network.layers[i].outputs;
        p.map(
            "fit_product_checkpoint",
            count,
            vec![
                A(self.product),
                A(self.layers[i].product),
                A(cache.clock),
                U(cache.steps),
                U(count),
                U(restore.into()),
                A(w.state),
            ],
        )
    }

    fn apply(&self, p: &mut Plan<'_>, w: &Weights, average: bool, rollout: bool) -> Result<()> {
        if (average || rollout) && self.layers.iter().any(|s| s.replay_blocks.is_some()) {
            return Err("fit replay requires a training pass at current weights".into());
        }
        if self.compact && average && !rollout {
            return Err("frozen pullback requires the forward weights".into());
        }
        let predict = rollout && (self.compact || p.supports("fit_hidden_predict")?);
        let products = self.retention.window().filter(|_| !average);
        let replaying = !rollout && products.is_some();
        let n = &w.network;
        let rows = self.rows;
        let values = if average { w.average } else { w.values };
        for (i, &l) in n.layers.iter().enumerate() {
            let s = &self.layers[i];
            let next = self.layers.get(i + 1).map_or(0, |a| a.input);
            let access = self.retention.access(i, l, self.compact, replaying);
            if access == Access::Skip {
                continue;
            }
            let restore = access != Access::Compute;
            if !restore && i == n.decoder && n.decoder > 0 {
                self.splice_history(p, n, s.input)?;
            }
            let record = s.replay_blocks.is_some()
                || (!restore && self.compact && hidden(l) && (!rollout || products.is_some()));
            let product = if record && self.retention.at(i).clock == 0 {
                s.product
            } else {
                self.product
            };
            if !restore {
                p.product(
                    Matrix::new(s.input, rows, l.inputs),
                    Matrix::new(w.packed + 2 * u64::from(l.start), l.inputs, l.outputs),
                    Matrix::new(product, rows, l.outputs),
                );
            }
            if let Some(cache) = products
                && s.product != 0
                && !record
            {
                self.checkpoint(p, w, i, cache, restore)?;
            }
            let bias = offset(values, l.start + l.weights());
            let prediction = if next == 0 { self.prediction } else { 0 };
            let slope = if predict { 0 } else { s.slope };
            if record {
                self.hidden_record(p, w, i, product, bias, next)?;
            } else if hidden(l) && (predict || access == Access::Boundary) {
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
        seed: Matrix,
        gradient: Option<Ptr>,
    ) -> Result<()> {
        let s = &self.layers[i];
        let l = w.network.layers[i];
        if self.compact && hidden(l) {
            return self.hidden_replay(p, w, i, seed);
        }
        let bias = l.start + l.weights();
        let mut args = vec![A(seed.data)];
        let chains = if s.replay_blocks.is_some() {
            if gradient.is_none() {
                return Err("fit product replay requires parameter gradients".into());
            }
            args.push(A(s.product));
            "fit_hidden_product_chains"
        } else {
            args.extend([A(s.slope), A(s.z)]);
            "fit_hidden_chains"
        };
        args.extend([A(s.stats), A(offset(w.values, bias)), A(self.packed)]);
        // Limit the per-row scratch space to 16 KiB.
        if gradient.is_none() && hidden(l) && l.outputs <= 4096 && p.supports("fit_hidden_input")? {
            args.extend([U(l.outputs), U(seed.cols), A(w.state)]);
            return p.grid_shared("fit_hidden_input", [self.rows, 1, 1], 4 * l.outputs, args);
        }
        let rows = self.rows;
        let tiles = rows.div_ceil(32).min(128);
        if gradient.is_some()
            && hidden(l)
            && let Some(blocks) = channel_chains(rows, l.outputs, tiles)
            && p.supports(chains)?
        {
            if s.replay_blocks.is_some_and(|n| n != blocks) {
                return Err("fit replay chain count changed".into());
            }
            args.extend([A(self.dx), U(rows), U(l.outputs), U(seed.cols), A(w.state)]);
            p.grid(chains, [blocks, 1, 1], args)?;
            p.grid(
                "fit_channel_chains",
                [channels(l).div_ceil(BLOCK), tiles, 1],
                vec![A(self.dx), A(self.partial), U(channels(l))],
            )?;
        } else {
            if s.replay_blocks.is_some() {
                return Err("fit product replay lost its recorded channel layout".into());
            }
            args.extend([
                A(self.dx),
                A(self.dy),
                U(l.outputs),
                U(seed.cols),
                U(l.activation as u32),
                A(w.state),
            ]);
            p.grid("fit_hidden_pull", [rows, 1, 1], args)?;
            if gradient.is_none() {
                return Ok(());
            }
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
                    U(l.activation as u32),
                ],
            )?;
        }
        if let Some(g) = gradient {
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
        }
        Ok(())
    }

    /// Only the latest frozen input cotangent is eligible. At graph
    /// construction the packed and product slabs are still uninitialized.
    pub(crate) fn input_slice<'a>(
        &self,
        p: &mut Plan<'_>,
        w: &Weights,
        blas: &Blas,
        search: &'a Search,
        live: std::ops::Range<u32>,
    ) -> Result<Bound<'a>> {
        let l = w.network.layers[0];
        let Some(([x, wt, y], 1)) = p.products().last() else {
            return Err("missing actor input cotangent".into());
        };
        if x.data != self.packed
            || wt.data != w.packed
            || y.data != self.input_bar
            || y.shape() != (self.rows, l.inputs)
            || x.cols != l.outputs
            || x.transposed
            || !wt.transposed
        {
            return Err("expected the complete input pullback".into());
        }
        // The probe needs a scratch weight matrix. The product slab of
        // rows * widest elements is reused after the probe by fit_slice.
        if u64::from(l.weights()) > u64::from(self.rows) * u64::from(w.network.widest()) {
            return Err("insufficient actor workspace for input slice verification".into());
        }
        search.bind(p, blas, self.product, live)
    }

    pub(crate) fn reverse(
        &self,
        p: &mut Plan<'_>,
        w: &Weights,
        gradient: Option<Ptr>,
    ) -> Result<()> {
        let n = &w.network;
        let rows = self.rows;
        if self.compact && gradient.is_some() {
            return Err("parameter gradient requested from a frozen pass".into());
        }
        let mut seed = Matrix::new(self.seed, rows, n.actions).stored(Storage::Float);
        for (i, &l) in n.layers.iter().enumerate().rev() {
            let s = &self.layers[i];
            self.pull_activation(p, w, i, seed, gradient)?;
            let adj = Matrix::new(self.packed, rows, l.outputs);
            if let Some(g) = gradient {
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
            // Fitting treats observations as constants. Keep the full primal
            // in the weight gradient above, but propagate only the latent
            // prefix through the splice. The seed carries its own row stride.
            let splice = i == n.decoder && n.decoder > 0 && gradient.is_none();
            let padded = if splice { aligned_splice(p, n)? } else { None };
            let columns = if gradient.is_some() {
                n.adjoint_columns(i, false)
            } else {
                padded.unwrap_or(l.inputs)
            };
            if columns == 0 {
                break;
            }
            let dst = if i == 0 { self.input_bar } else { self.product };
            seed = Matrix::new(dst, rows, columns);
            p.product(
                adj,
                Matrix::new(w.packed + 2 * u64::from(l.start), columns, l.outputs).transpose(),
                seed,
            );
            if splice {
                let size = rows * n.history;
                let (name, mode) =
                    padded.map_or(("fit_slice", 1), |stride| ("fit_history_pull", stride));
                p.map(
                    name,
                    size,
                    vec![
                        A(seed.data),
                        A(self.history_bar),
                        U(size),
                        U(n.history),
                        U(n.latent),
                        U(mode),
                    ],
                )?;
            }
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn allocate_fit(n: &Network, rows: u32, retain: bool) -> Result<(Pass, usize)> {
        let mut cursor = 256usize;
        let pass = Pass::storage(n, rows, false, Retention::NONE, retain, |bytes| {
            let p = cursor;
            cursor = cursor.checked_add(bytes).ok_or("test storage overflow")?;
            Ok(p as u64)
        })?;
        Ok((pass, cursor - 256))
    }

    #[test]
    fn replay_fits_save_only_two_fp32_channels_less_one_bf16_product() -> Result<()> {
        let actor = Network::new(
            &[786, 2048, 1024, 512, 256, 32],
            &[989, 2048, 1024, 512, 256, 29],
        )?;
        let critic = Network::value(&[918, 256, 128, 1])?;
        for (network, rows, widths) in [(&actor, 16384, 7680), (&critic, 65536, 384)] {
            let (control, full) = allocate_fit(network, rows, false)?;
            let (fit, packed) = allocate_fit(network, rows, true)?;
            assert_eq!(full - packed, rows as usize * widths * (4 + 4 - 2));
            assert!(fit.retention.window().is_none());
            assert!(!fit.compact);
            for ((s, c), l) in fit.layers.iter().zip(&control.layers).zip(&network.layers) {
                assert!(s.input > 0 && s.stats > 0);
                assert!(c.product == 0 && c.slope > 0 && c.z > 0 && c.replay_blocks.is_none());
                let replay = hidden(*l);
                assert_eq!(s.replay_blocks, replay.then_some(1024));
                assert_eq!(s.slope == 0, replay);
                assert_eq!(s.z == 0, replay);
                assert_eq!(s.product != 0, replay);
            }
            assert!(fit.layers.windows(2).all(|w| w[0].input != w[1].input));
        }
        Ok(())
    }

    #[test]
    fn replay_preserves_generic_channels_and_never_shares_a_rollout_tape() -> Result<()> {
        let network = Network::value(&[63, 2049, 2048, 51, 1])?;
        let (short, bytes) = allocate_fit(&network, 23, true)?;
        assert_eq!(bytes, allocate_fit(&network, 23, false)?.1);
        assert!(
            short
                .layers
                .iter()
                .all(|s| s.replay_blocks.is_none() && s.slope > 0 && s.z > 0)
        );
        let (fit, _) = allocate_fit(&network, 24, true)?;
        assert_eq!(fit.layers[0].replay_blocks, None);
        assert!(fit.layers[0].product == 0 && fit.layers[0].z > 0 && fit.layers[0].slope > 0);
        assert_eq!(fit.layers[1].replay_blocks, Some(8));
        assert_eq!(fit.layers[2].replay_blocks, Some(8));
        assert_eq!(fit.layers[3].replay_blocks, None);
        assert!(Pass::storage(&network, 24, true, Retention::NONE, true, |_| panic!()).is_err());
        let w = retention::fixture(Network::value(&[57, 128, 1])?);
        let window = Retention::bind(&w, Some((256, 64)), 0, true)?;
        assert!(Pass::storage(&w.network, 24, false, window, true, |_| panic!()).is_err());
        Ok(())
    }

    #[test]
    fn splice_alignment_respects_both_matrix_capacities() -> Result<()> {
        let net = Network::new(&[7, 13, 3], &[13, 16, 4])?;
        let layer = net.layers[net.decoder];
        assert_eq!(splice_columns(layer, 16), 16);
        assert_eq!(splice_columns(layer, 15), 13);
        let wider_gap = Layer {
            inputs: 12,
            ..layer
        };
        let linear = Layer {
            activation: Activation::Linear,
            ..layer
        };
        assert_eq!(splice_columns(wider_gap, 16), 12);
        assert_eq!(splice_columns(linear, 16), 13);
        Ok(())
    }

    #[test]
    fn frozen_inputs_are_transient_but_products_live_for_the_entire_window() -> Result<()> {
        let network = Network::new(&[7, 19, 3], &[13, 16, 4])?;
        let window = Products { clock: 8, steps: 5 };
        let rows = 17;
        let mut next = 256;
        let mut sizes = std::collections::BTreeMap::new();
        let weights = retention::fixture(network.clone());
        let plan = Retention::bind(&weights, Some((window.clock, window.steps)), 0, true)?;
        let pass = Pass::buffers(&network, rows, true, plan, |bytes| {
            let ptr = next;
            sizes.insert(ptr, bytes);
            next += (bytes as u64).next_multiple_of(256);
            Ok(ptr)
        })?;
        let total = (rows * window.steps) as usize;
        assert!(pass.layers.iter().all(|s| s.input == pass.input));
        assert_eq!(sizes[&pass.input], rows as usize * 2 * 19);
        for i in [0, 2] {
            let s = &pass.layers[i];
            assert_eq!(
                sizes[&s.product],
                2 * total * network.layers[i].outputs as usize
            );
            assert_eq!(sizes[&s.stats], 3 * 4 * total);
            assert_eq!((s.z, s.slope), (0, 0));
        }
        assert_ne!(pass.layers[0].product, pass.layers[2].product);
        assert_ne!(pass.layers[1].slope, 0);
        assert_eq!(pass.layers[3].product, 0);
        assert_eq!((pass.partial, pass.weights_bar), (0, 0));
        Ok(())
    }

    #[test]
    fn channel_chains_fit_local_columns_and_reuse_only_allocated_rows() {
        assert_eq!(channel_chains(23, 1, 1), None);
        assert_eq!(channel_chains(24, 8 * BLOCK, 1), Some(8));
        assert_eq!(channel_chains(33, 17, 2), None);
        assert_eq!(channel_chains(48, 17, 2), Some(16));
        assert_eq!(channel_chains(16384, 8 * BLOCK + 1, 128), None);
        assert_eq!(channel_chains(16384, 8 * BLOCK, 128), Some(1024));
    }
}
