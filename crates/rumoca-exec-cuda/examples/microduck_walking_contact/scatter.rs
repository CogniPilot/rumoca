// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Capture one deterministic gradient-norm reduction for the walking solver.

#[path = "../common/scatter.rs"]
mod runtime;

use crate::Result;
use rumoca_exec_cuda::{CUdeviceptr, CUstream, CudaDriver, CudaError, CudaGraphStage};
use std::path::Path;

const DOFS: usize = 21;

/// Retain the CUB modules and storage for the lifetime of the captured graph.
pub(super) struct Scatter<'device> {
    pointers: [CUdeviceptr; 4],
    reset: [CudaGraphStage<'static>; 2],
    enqueue: Box<dyn Fn(CUstream) -> std::result::Result<(), CudaError> + 'device>,
}

impl<'device> Scatter<'device> {
    pub(super) fn prepare(
        device: &'device CudaDriver,
        radix: &Path,
        binned: &Path,
        worlds: usize,
    ) -> Result<Self> {
        if worlds == 0 || worlds > i32::MAX as usize / DOFS {
            return Err(format!("invalid walking gradient scatter world count {worlds}").into());
        }
        let output = super::real(device, &vec![0.0; worlds])?;
        let scatter = runtime::Scatter::new(device, radix, binned, DOFS * worlds, output, worlds)?;
        let [keys, values, count, _] = scatter.producer();
        Ok(Self {
            pointers: [keys, values, count, output],
            reset: scatter.reset_stages(),
            enqueue: Box::new(move |stream| {
                scatter
                    .enqueue(device, stream)
                    .map_err(|e| CudaError::InvalidInput {
                        operation: "walking gradient scatter",
                        message: e.to_string(),
                    })
            }),
        })
    }

    /// Packed (world, lane) keys, squared gradients, record count and per-world norm.
    pub(super) fn pointers(&self) -> [CUdeviceptr; 4] {
        self.pointers
    }

    /// Only reset producer scratch. The solver clears the norm on refreshed
    /// worlds and rescales the previous norm on unchanged search directions.
    pub(super) fn reset_stages(&self) -> [CudaGraphStage<'static>; 2] {
        self.reset
    }

    pub(super) fn stage<'a>(&'a self, predecessors: &'a [usize]) -> CudaGraphStage<'a> {
        CudaGraphStage::Capture {
            enqueue: self.enqueue.as_ref(),
            predecessors,
        }
    }
}
