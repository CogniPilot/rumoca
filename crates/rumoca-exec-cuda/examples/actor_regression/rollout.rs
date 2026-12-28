// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Forward inference and the input adjoint of a frozen actor or value network.
//! Only the observation-dependent part of the actor has a state derivative.

mod partition;
pub(crate) mod schedule;
mod slopes;

use super::{
    Ptr, Result,
    blas::{
        Matrix,
        Storage::{self, Bfloat, Float},
    },
    graph::{Forward, Plan},
    network::{Activation, Network},
    precision::LayerPrecision,
};
use super::{storage::Storage as TapeStorage, value::Value};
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
    precision: LayerPrecision,
    split: Option<Partition>,
    backward: Option<Partition>,
}

pub(crate) struct Dense {
    pub(crate) network: Network,
    rows: u32,
    pub(crate) params: Ptr,
    packed: Ptr,
    lifted: Ptr,
    layers: Vec<LayerBuffers>,
    saved: Option<slopes::Tape>,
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
        alloc: impl FnMut(usize) -> Result<Ptr>,
    ) -> Result<Self> {
        Self::allocate(network, rows, state, schedule, None, alloc)
    }

    pub(crate) fn for_fit(
        network: &Network,
        storage: &TapeStorage<Value>,
        schedule: &schedule::Schedule,
        alloc: impl FnMut(usize) -> Result<Ptr>,
    ) -> Result<Self> {
        if storage.schedule.recompute || network.layers.len() != storage.tape.len() {
            return Err("value training requires an activation tape".into());
        }
        Self::allocate(
            network.clone(),
            storage.schedule.batch,
            storage.state,
            schedule,
            Some(storage),
            alloc,
        )
    }

    fn allocate(
        network: Network,
        rows: u32,
        state: Ptr,
        schedule: &schedule::Schedule,
        training: Option<&TapeStorage<Value>>,
        mut alloc: impl FnMut(usize) -> Result<Ptr>,
    ) -> Result<Self> {
        network.check(rows, rows)?;
        let mut layers = Vec::new();
        for (i, l) in network.layers.iter().enumerate() {
            let split = Partition::new(schedule, rows, l.outputs, l.inputs, false, &mut alloc)?;
            let backward = if training.is_none() && i >= network.decoder {
                Partition::new(schedule, rows, l.inputs, l.outputs, true, &mut alloc)?
            } else {
                None
            };
            let precision =
                LayerPrecision::new(&network, i, rows, split.is_some(), backward.is_some())?;
            let input_type = precision.input();
            let input = match training {
                Some(tape) if input_type == Bfloat => tape.tape[i].input,
                _ => alloc(input_type.bytes() as usize * (rows * l.inputs) as usize)?,
            };
            let slope = if let Some(tape) = training {
                tape.tape[i].slope
            } else if i >= network.decoder && i + 1 < network.layers.len() {
                alloc(4 * (rows * l.outputs) as usize)?
            } else {
                0
            };
            layers.push(LayerBuffers {
                input,
                slope,
                precision,
                split,
                backward,
            });
        }
        let bytes = 4 * (rows * network.widest()) as usize;
        let lifted = if layers.iter().any(|l| l.precision.needs_lifted_weights()) {
            alloc(4 * network.parameters as usize)?
        } else {
            0
        };
        Ok(Self {
            params: if let Some(t) = training {
                t.params
            } else {
                alloc(4 * network.parameters as usize)?
            },
            packed: if let Some(t) = training {
                t.packed
            } else {
                alloc(2 * network.parameters as usize)?
            },
            lifted,
            product: alloc(bytes)?,
            delta: alloc(bytes)?,
            input_bar: alloc(bytes)?,
            network,
            rows,
            layers,
            saved: None,
            state,
        })
    }

    /// Reuse the observation sweep for the value fit. Keep the input to
    /// scalar readouts wide through the dot, rounding only for the adjoint.
    pub(crate) fn predict(&self, plan: &mut Plan<'_>, store: &TapeStorage<Value>) -> Result<()> {
        self.pack(plan)?;
        if self.layers[0].precision.input() == Float {
            let size = self.rows * self.network.layers[0].inputs;
            plan.map(
                "fit_lift",
                size,
                vec![A(store.tape[0].input), A(self.input()), U(size)],
            )?;
        }
        self.forward(plan, store.prediction, false)?;
        for (i, layer) in self.layers.iter().enumerate().skip(1) {
            if layer.precision.input() == Float {
                let size = self.rows * self.network.layers[i].inputs;
                plan.map(
                    "fit_cast",
                    size,
                    vec![A(layer.input), A(store.tape[i].input), U(size)],
                )?;
            }
        }
        Ok(())
    }

    pub(crate) fn count(&self) -> usize {
        self.network.parameters as usize
    }

    pub(crate) fn packed_inputs(&self) -> impl Iterator<Item = (Ptr, usize)> + '_ {
        self.layers
            .iter()
            .zip(&self.network.layers)
            .filter(|(t, _)| t.precision.input() == Bfloat)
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
        self.layers[0].precision.input().bytes() as u32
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
        self.evaluate(plan, prediction, remat, 0)
    }

    pub(crate) fn record(&self, plan: &mut Plan<'_>, prediction: Ptr, step: usize) -> Result<()> {
        self.evaluate(plan, prediction, false, step)
    }

    fn evaluate(
        &self,
        plan: &mut Plan<'_>,
        prediction: Ptr,
        remat: bool,
        step: usize,
    ) -> Result<()> {
        for (i, &l) in self.network.layers.iter().enumerate() {
            let p = &self.layers[i].precision;
            let next = self
                .layers
                .get(i + 1)
                .map_or(Bfloat, |l| l.precision.input());
            let activation = p.activation(remat, next);
            let mut x = self.layers[i].input;
            if p.original_weights(remat) && p.input() == Bfloat {
                plan.map("fit_lift", l.inputs, vec![A(x), A(self.delta), U(l.inputs)])?;
                x = self.delta;
            }
            let op = Forward {
                input: x,
                params: self.params,
                packed: if p.original_weights(remat) {
                    self.params
                } else {
                    self.weights(p.input())
                },
                product: self.product,
                next: self.layers.get(i + 1).map(|t| t.input),
                slope: self.slope(i, step),
                prediction,
                state: self.state,
            };
            if let Some(split) = &self.layers[i].split {
                split.launch(plan, x, self.product, self.state)?;
                op.activate(plan, l, self.rows, activation)?;
            } else {
                op.forward(plan, l, self.rows, activation)?;
            }
        }
        Ok(())
    }

    fn adjoint(&self, i: usize) -> (Storage, Storage) {
        self.layers[i].precision.adjoint()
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
        self.backward_at(plan, seed, stride, slope, 0)
    }

    pub(crate) fn backward_at(
        &self,
        plan: &mut Plan<'_>,
        seed: Ptr,
        stride: u32,
        slope: Ptr,
        step: usize,
    ) -> Result<()> {
        let n = &self.network;
        for i in (n.decoder..n.layers.len()).rev() {
            let l = n.layers[i];
            let end = i + 1 == self.layers.len();
            let derivative = if end { slope } else { self.slope(i, step) };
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
                    U(self.layers[i].precision.round_seed().into()),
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn scalar_actor_adjoint_has_widened_weights_at_a_packed_boundary() -> Result<()> {
        let network = Network::new(&[3, 2], &[6, 1])?;
        let mut next = 0x1000;
        let dense = Dense::new(
            network,
            8,
            16,
            &schedule::Schedule::parse("split_k=[]")?,
            |n| {
                let address = next;
                next += n.next_multiple_of(16) as u64;
                Ok(address)
            },
        )?;
        let (input, _) = dense.adjoint(dense.network.decoder);
        assert_eq!(input, Float);
        assert_ne!(
            dense.weights(input),
            0,
            "no backing memory for readout pullback"
        );
        Ok(())
    }
}
