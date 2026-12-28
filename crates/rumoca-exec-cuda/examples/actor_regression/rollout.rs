// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Forward inference and the input adjoint of a frozen actor or value network.
//! Only the observation-dependent part of the actor has a state derivative.

mod partition;
pub(crate) mod schedule;

use super::{
    Ptr, Result,
    blas::{
        Matrix,
        Storage::{self, Bfloat, Float},
    },
    graph::{Forward, Plan},
    network::{Activation, Network},
};
use partition::Partition;
use rumoca_exec_cuda::CudaKernelArgument::{Address as A, Unsigned as U};

impl Network {
    pub(crate) fn value(widths: &[u32]) -> Result<Self> {
        if widths.len() < 2
            || widths.last() != Some(&1)
            || widths.iter().any(|&w| w == 0 || w > i32::MAX as u32)
        {
            return Err("expected a scalar value network".into());
        }
        let mut net = Self {
            layers: Vec::new(),
            parameters: 0,
            decoder: 0,
            history: widths[0],
            goals: 0,
            actions: 1,
            latent: 0,
        };
        net.append(widths, Activation::Linear, 1)?;
        Ok(net)
    }
}

struct LayerBuffers {
    input: Ptr,
    slope: Ptr,
    input_type: Storage,
    result_type: Storage,
    split: Option<Partition>,
    backward: Option<Partition>,
}

pub(crate) struct Dense {
    network: Network,
    rows: u32,
    pub(crate) params: Ptr,
    packed: Ptr,
    lifted: Ptr,
    layers: Vec<LayerBuffers>,
    product: Ptr,
    delta: Ptr,
    state: Ptr,
    pub(crate) input_bar: Ptr,
}

impl Dense {
    /// The allocator owns every referenced buffer for the lifetime of the graph.
    pub(crate) fn new(
        network: Network,
        rows: u32,
        state: Ptr,
        schedule: &schedule::Schedule,
        mut alloc: impl FnMut(usize) -> Result<Ptr>,
    ) -> Result<Self> {
        network.check(rows, rows)?;
        let mut layers = Vec::new();
        for (i, l) in network.layers.iter().enumerate() {
            // A matrix-vector reduction feeds the activation without an intervening
            // packed store. Concatenation and the encoder input remain packed.
            let boundary = network.goals > 0 && (i == 0 || i == network.decoder);
            let input_type = if !boundary && (rows == 1 || l.outputs == 1) {
                Float
            } else {
                Bfloat
            };
            let split = Partition::new(schedule, rows, l.outputs, l.inputs, false, &mut alloc)?;
            let backward = if i >= network.decoder {
                Partition::new(schedule, rows, l.inputs, l.outputs, true, &mut alloc)?
            } else {
                None
            };
            let result_type = if rows == 1 || l.outputs == 1 || split.is_some() {
                Float
            } else {
                Bfloat
            };
            let input = alloc(input_type.bytes() as usize * (rows * l.inputs) as usize)?;
            let slope = if i >= network.decoder && i + 1 < network.layers.len() {
                alloc(4 * (rows * l.outputs) as usize)?
            } else {
                0
            };
            layers.push(LayerBuffers {
                input,
                slope,
                input_type,
                result_type,
                split,
                backward,
            });
        }
        let bytes = 4 * (rows * network.widest()) as usize;
        let lifted = if layers.iter().any(|l| l.input_type == Float) {
            alloc(4 * network.parameters as usize)?
        } else {
            0
        };
        Ok(Self {
            params: alloc(4 * network.parameters as usize)?,
            packed: alloc(2 * network.parameters as usize)?,
            lifted,
            product: alloc(bytes)?,
            delta: alloc(bytes)?,
            input_bar: alloc(bytes)?,
            network,
            rows,
            layers,
            state,
        })
    }

    pub(crate) fn count(&self) -> usize {
        self.network.parameters as usize
    }

    pub(crate) fn packed_inputs(&self) -> impl Iterator<Item = (Ptr, usize)> + '_ {
        self.layers
            .iter()
            .zip(&self.network.layers)
            .filter(|(t, _)| t.input_type == Bfloat)
            .map(|(t, l)| (t.input, (self.rows * l.inputs) as usize))
    }

    pub(crate) fn input(&self) -> Ptr {
        self.layers[0].input
    }
    pub(crate) fn decoder_input(&self) -> Ptr {
        self.layers[self.network.decoder].input
    }
    pub(crate) fn dimensions(&self) -> [u32; 4] {
        let n = &self.network;
        [n.goals, n.latent, n.history, n.actions]
    }

    pub(crate) fn input_bytes(&self) -> u32 {
        self.layers[0].input_type.bytes() as u32
    }
    pub(crate) fn bar_bytes(&self) -> u32 {
        self.adjoint(self.network.decoder).1.bytes() as u32
    }

    fn weights(&self, precision: Storage) -> Ptr {
        match precision {
            Float => self.lifted,
            Bfloat => self.packed,
        }
    }

    pub(crate) fn pack(&self, plan: &mut Plan<'_>) -> Result<()> {
        let count = self.network.parameters;
        plan.map(
            "fit_cast",
            count,
            vec![A(self.params), A(self.packed), U(count)],
        )?;
        for (data, l) in self.layers.iter().zip(&self.network.layers) {
            for p in [data.split.as_ref(), data.backward.as_ref()]
                .into_iter()
                .flatten()
            {
                p.pack(plan, self.packed + 2 * u64::from(l.start))?;
            }
        }
        if self.lifted != 0 {
            plan.map(
                "fit_lift",
                count,
                vec![A(self.packed), A(self.lifted), U(count)],
            )?;
        }
        Ok(())
    }

    pub(crate) fn forward(&self, plan: &mut Plan<'_>, prediction: Ptr, remat: bool) -> Result<()> {
        for (i, &l) in self.network.layers.iter().enumerate() {
            let mut input = self.layers[i].input_type;
            let mut x = self.layers[i].input;
            let fused = remat && self.rows == 1 && l.outputs != 1;
            if fused && input == Bfloat {
                plan.map("fit_lift", l.inputs, vec![A(x), A(self.delta), U(l.inputs)])?;
                x = self.delta;
                input = Float;
            }
            let result = self.layers[i].result_type;
            let next = self.layers.get(i + 1).map_or(Bfloat, |x| x.input_type);
            let op = Forward {
                input: x,
                params: self.params,
                packed: if fused {
                    self.params
                } else {
                    self.weights(input)
                },
                product: self.product,
                next: self.layers.get(i + 1).map(|t| t.input),
                slope: self.layers[i].slope,
                prediction,
                state: self.state,
            };
            let storage = [input, result, next];
            if let Some(split) = &self.layers[i].split {
                split.launch(plan, x, self.product, self.state)?;
                op.activate(plan, l, self.rows, storage, false)?;
            } else {
                op.forward(
                    plan,
                    l,
                    self.rows,
                    storage,
                    self.rows == 1 && l.outputs == 1,
                )?;
            }
        }
        Ok(())
    }

    fn adjoint(&self, i: usize) -> (Storage, Storage) {
        let layer = self.network.layers[i];
        if self.rows == 1 || layer.outputs == 1 {
            (Float, Float)
        } else if self.layers[i].backward.is_some() {
            (Bfloat, Float)
        } else {
            (Bfloat, Bfloat)
        }
    }

    /// The encoder consumes only exogenous goals. The first transposed
    /// decoder product must include the history, even during truncated BPTT.
    pub(crate) fn backward(
        &self,
        plan: &mut Plan<'_>,
        seed: Ptr,
        stride: u32,
        slope: Ptr,
    ) -> Result<()> {
        let n = &self.network;
        for i in (n.decoder..n.layers.len()).rev() {
            let l = n.layers[i];
            let end = i + 1 == self.layers.len();
            let derivative = if end { slope } else { self.layers[i].slope };
            let size = self.rows * l.outputs;
            let (input, output) = self.adjoint(i);
            let incoming = if end { Bfloat } else { self.adjoint(i + 1).1 };
            plan.map(
                "fit_sensitivity",
                size,
                vec![
                    A(if end { seed } else { 0 }),
                    A(self.input_bar),
                    A(derivative),
                    A(if input == Bfloat { self.delta } else { 0 }),
                    A(if input == Float { self.delta } else { 0 }),
                    U(size),
                    U(stride),
                    A(self.state),
                    U(incoming.bytes() as u32),
                    U(
                        (self.rows == 1 && (end || (i + 2 == self.layers.len() && n.actions == 1)))
                            .into(),
                    ),
                ],
            )?;
            if let Some(split) = &self.layers[i].backward {
                split.launch(plan, self.delta, self.input_bar, self.state)?;
                continue;
            }
            let columns = if i == 0 {
                l.inputs
            } else {
                n.adjoint_columns(i, true)
            };
            let weight = if self.rows == 1 {
                self.params
            } else {
                self.weights(input)
            };
            plan.product(
                Matrix::new(self.delta, self.rows, l.outputs).stored(input),
                Matrix::new(
                    weight + input.bytes() * u64::from(l.start),
                    columns,
                    l.outputs,
                )
                .stored(input)
                .transpose(),
                Matrix::new(self.input_bar, self.rows, columns).stored(output),
            );
        }
        Ok(())
    }
}
