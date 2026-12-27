// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Allocate all device data before capture. The network's latent output
//! occupies the leading columns of the first decoder input.

use super::{Ptr, Result, network::Network, sample::Sample};
use rumoca_exec_cuda::{CudaDriver, CudaGraph, CudaGraphStage};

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

pub(super) struct Storage {
    pub(super) full_adjoint: bool,
    pub(super) data: Batch,
    pub(super) before: Ptr,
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

impl Batch {
    fn new(driver: &CudaDriver, sample: &Sample) -> Result<Self> {
        let bytes = |values: &[u8]| -> Result<Ptr> {
            let p = driver.alloc_bytes(values.len())?;
            driver.copy_bytes_h2d(p, values)?;
            Ok(p)
        };
        Ok(Self {
            history: Inputs {
                pool: bytes(&sample.history.values)?,
                map: bytes(&sample.history.mapping)?,
            },
            goals: Inputs {
                pool: bytes(&sample.goals.values)?,
                map: bytes(&sample.goals.mapping)?,
            },
            ids: bytes(&sample.inputs)?,
            weight: upload(driver, &sample.weight)?,
            paired: upload(driver, &sample.paired)?,
            target: upload(driver, &sample.target)?,
            scale: upload(driver, &sample.scale)?,
            mirror: bytes(&sample.mirror)?,
        })
    }
}

fn upload(driver: &CudaDriver, values: &[f32]) -> Result<Ptr> {
    let ptr = driver.alloc::<f32>(values.len())?;
    driver.copy_h2d(ptr, values)?;
    Ok(ptr)
}

impl Storage {
    pub(super) fn new(
        driver: &CudaDriver,
        sample: &Sample,
        full_adjoint: bool,
        recompute: bool,
    ) -> Result<Self> {
        let net = &sample.network;
        let n = sample.batch as usize;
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
            full_adjoint,
            data: Batch::new(driver, sample)?,
            before: upload(driver, &sample.initial)?,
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
            losses: real(sample.rates.len())?,
            product: scratch,
            delta: packed(2 * n * max_width)?,
            grad_a: packed(max_weights)?,
            grad_b: packed(max_weights)?,
            partial: real((BIAS_TILES as usize * max_width).max(2 * TILES as usize))?,
        })
    }

    pub(super) fn reset<'d>(&self, driver: &'d CudaDriver, net: &Network) -> Result<CudaGraph<'d>> {
        let size = net.parameters as usize * 4;
        let zero = |destination, bytes| CudaGraphStage::Fill {
            destination,
            byte: 0,
            bytes,
            predecessors: &[],
        };
        let stages = [
            CudaGraphStage::Copy {
                source: self.before,
                destination: self.params,
                bytes: size,
                predecessors: &[],
            },
            zero(self.first, size),
            zero(self.second, size),
            zero(self.state, 24),
        ];
        // SAFETY: all buffers are live allocations in this context, the four
        // writes are disjoint and the read-only initial vector cannot alias.
        Ok(unsafe { driver.build_graph(&stages)? })
    }
}
