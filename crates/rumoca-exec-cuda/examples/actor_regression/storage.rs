// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Allocate all device data before capture. The network's latent output
//! occupies the leading columns of the first decoder input.

use super::{Ptr, Result, graph::Plan, network::Network};
use rumoca_exec_cuda::CudaDriver;

pub(crate) const TILES: u32 = 1024;
pub(crate) const BIAS_TILES: u32 = 64;

pub(crate) struct Inputs {
    pub(crate) pool: Ptr,
    pub(crate) map: Ptr,
}

pub(crate) struct Batch {
    pub(crate) history: Inputs,
    pub(crate) goals: Inputs,
    pub(crate) ids: Ptr,
    pub(crate) reuse_pool: Option<u32>,
    pub(crate) rates: Ptr,
    pub(crate) completed: Ptr,
    pub(crate) weight: Ptr,
    pub(crate) paired: Ptr,
    pub(crate) target: Ptr,
    pub(crate) scale: Ptr,
    pub(crate) mirror: Ptr,
}

pub(crate) struct Tape {
    pub(crate) input: Ptr,
    pub(crate) slope: Ptr,
    pub(crate) product: Ptr,
}

#[derive(Clone, Copy)]
pub(crate) struct Schedule {
    pub(crate) full_adjoint: bool,
    pub(crate) recompute: bool,
    pub(crate) batch: u32,
    pub(crate) steps: u32,
}

/// The input and scalar loss define the two ends of a shared MLP sweep.
/// Mirror supervision consumes a second branch of the same minibatch.
pub(crate) trait Objective: Sized {
    const MIRROR: bool;
    const BETA2: f32;
    const ELEMENT_LIMIT: f32;
    fn schedule(&self) -> [Ptr; 3];
    fn reuse_pool(&self) -> Option<u32> {
        None
    }
    fn gather(&self, plan: &mut Plan<'_>, net: &Network, b: &Storage<Self>, ids: Ptr)
    -> Result<()>;
    fn loss(&self, plan: &mut Plan<'_>, net: &Network, b: &Storage<Self>, ids: Ptr) -> Result<()>;
}

/// Shared across layers and minibatches. Only the independent maps use
/// pool order. Every contraction over samples still sees draw order.
pub(super) struct Expansion {
    pub(super) identity: Ptr,
    pub(super) gradient: Ptr,
    pub(super) input: Ptr,
    pub(super) delta: Ptr,
    pub(super) loss: Ptr,
}

pub(crate) struct Storage<D = Batch> {
    pub(super) pool: u32,
    pub(super) expansion: Option<Expansion>,
    pub(crate) schedule: Schedule,
    pub(crate) data: D,
    pub(crate) params: Ptr,
    pub(crate) first: Ptr,
    pub(crate) second: Ptr,
    pub(crate) grad: Ptr,
    pub(crate) packed: Ptr,
    pub(crate) tape: Vec<Tape>,
    pub(crate) state: Ptr,
    pub(crate) prediction: Ptr,
    pub(crate) seed: Ptr,
    pub(crate) loss: Ptr,
    pub(crate) losses: Ptr,
    pub(crate) product: Ptr,
    pub(crate) delta: Ptr,
    pub(crate) grad_a: Ptr,
    pub(crate) grad_b: Ptr,
    pub(crate) partial: Ptr,
}

impl<D: Objective> Storage<D> {
    pub(crate) fn allocate(
        driver: &CudaDriver,
        net: &Network,
        data: D,
        schedule: Schedule,
        params: Option<Ptr>,
    ) -> Result<Self> {
        net.check(schedule.batch, 1)?;
        let pool = data.reuse_pool().unwrap_or(schedule.batch);
        let n = pool as usize;
        let branches = 1 + usize::from(D::MIRROR);
        let rows = branches * n;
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
        let expansion = if data.reuse_pool().is_some() {
            if pool == 0 || pool >= schedule.batch || schedule.recompute || !D::MIRROR {
                return Err("invalid row reuse plan".into());
            }
            let indices = (0..pool).flat_map(u32::to_ne_bytes).collect::<Vec<_>>();
            let identity = driver.alloc_bytes(indices.len())?;
            driver.copy_bytes_h2d(identity, &indices)?;
            let full = schedule.batch as usize;
            Some(Expansion {
                identity,
                gradient: real(rows * max_width)?,
                input: packed(2 * full * max_width)?,
                delta: packed(2 * full * max_width)?,
                loss: real(full * net.actions as usize)?,
            })
        } else {
            None
        };
        let scratch = packed(rows * max_width)?;
        for layer in &net.layers {
            tape.push(Tape {
                input: packed(rows * layer.inputs as usize)?,
                slope: if recompute {
                    0
                } else {
                    real(rows * layer.outputs as usize)?
                },
                product: if recompute {
                    packed(rows * layer.outputs as usize)?
                } else {
                    scratch
                },
            });
        }
        let cells = n * net.actions as usize;
        Ok(Self {
            pool,
            expansion,
            schedule,
            data,
            params: match params {
                Some(address) => address,
                None => real(count)?,
            },
            first: real(count)?,
            second: real(count)?,
            grad: real(count)?,
            packed: packed(count)?,
            tape,
            state: driver.alloc_bytes(24)?,
            prediction: real(branches * cells)?,
            seed: real(branches * cells)?,
            loss: real(cells)?,
            losses: real(schedule.steps as usize)?,
            product: scratch,
            delta: packed(rows * max_width)?,
            grad_a: packed(max_weights)?,
            grad_b: if D::MIRROR { packed(max_weights)? } else { 0 },
            partial: real((BIAS_TILES as usize * max_width).max(2 * TILES as usize))?,
        })
    }
}
