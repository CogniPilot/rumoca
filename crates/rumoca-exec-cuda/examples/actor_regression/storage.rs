// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Allocate all device data before capture. The network's latent output
//! occupies the leading columns of the first decoder input.

use super::{Ptr, Result, network::Network};
use rumoca_exec_cuda::CudaDriver;

pub(super) const TILES: u32 = 1024;
pub(super) const BIAS_TILES: u32 = 64;

pub(super) struct Inputs {
    pub(super) pool: Ptr,
    pub(super) map: Ptr,
}

pub(super) struct Batch {
    pub(super) history: Inputs,
    pub(super) goals: Inputs,
    pub(super) ids: Ptr,
    pub(super) rates: Ptr,
    pub(super) completed: Ptr,
    pub(super) weight: Ptr,
    pub(super) paired: Ptr,
    pub(super) target: Ptr,
    pub(super) scale: Ptr,
    pub(super) mirror: Ptr,
}

pub(super) struct Tape {
    pub(super) input: Ptr,
    pub(super) slope: Ptr,
    pub(super) product: Ptr,
}

#[derive(Clone, Copy)]
pub(super) struct Schedule {
    pub(super) full_adjoint: bool,
    pub(super) recompute: bool,
    pub(super) batch: u32,
    pub(super) steps: u32,
}

pub(super) struct Storage {
    pub(super) schedule: Schedule,
    pub(super) data: Batch,
    pub(super) params: Ptr,
    pub(super) first: Ptr,
    pub(super) second: Ptr,
    pub(super) grad: Ptr,
    pub(super) packed: Ptr,
    pub(super) tape: Vec<Tape>,
    pub(super) state: Ptr,
    pub(super) prediction: Ptr,
    pub(super) seed: Ptr,
    pub(super) loss: Ptr,
    pub(super) losses: Ptr,
    pub(super) product: Ptr,
    pub(super) delta: Ptr,
    pub(super) grad_a: Ptr,
    pub(super) grad_b: Ptr,
    pub(super) partial: Ptr,
}

impl Storage {
    pub(super) fn allocate(
        driver: &CudaDriver,
        net: &Network,
        data: Batch,
        schedule: Schedule,
    ) -> Result<Self> {
        let n = schedule.batch as usize;
        let recompute = schedule.recompute;
        let max_width = net.widest() as usize;
        let packed = |n| driver.alloc_bytes(2 * n);
        let real = |n| driver.alloc::<f32>(n);
        let count = net.parameters as usize;
        let max_weights = net
            .layers
            .iter()
            .map(|l| l.weights() as usize)
            .max()
            .unwrap();
        let mut tape = Vec::new();
        let scratch = packed(2 * n * max_width)?;
        for layer in &net.layers {
            tape.push(Tape {
                input: packed(2 * n * layer.inputs as usize)?,
                slope: if recompute {
                    0
                } else {
                    real(2 * n * layer.outputs as usize)?
                },
                product: if recompute {
                    packed(2 * n * layer.outputs as usize)?
                } else {
                    scratch
                },
            });
        }
        let cells = n * net.actions as usize;
        Ok(Self {
            schedule,
            data,
            params: real(count)?,
            first: real(count)?,
            second: real(count)?,
            grad: real(count)?,
            packed: packed(count)?,
            tape,
            state: driver.alloc_bytes(24)?,
            prediction: real(2 * cells)?,
            seed: real(2 * cells)?,
            loss: real(cells)?,
            losses: real(schedule.steps as usize)?,
            product: scratch,
            delta: packed(2 * n * max_width)?,
            grad_a: packed(max_weights)?,
            grad_b: packed(max_weights)?,
            partial: real((BIAS_TILES as usize * max_width).max(2 * TILES as usize))?,
        })
    }
}
