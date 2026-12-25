// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the generated SONIC 089 inertia entry's prepared tile descriptors.

use crate::{Arg, Result, warp_abi};
use rumoca_exec_cuda::{CUdeviceptr, CUmodule, CudaDriver, CudaError};

pub(crate) const ENTRY: &str = "SonicResidentInertiaAbi";
pub(crate) const LANES: u32 = 32;
const DOFS: usize = 61;
const MASS: usize = 654;
const WORD: usize = size_of::<f32>();
const CUDA_ERROR_NOT_FOUND: i32 = 500;
const MATRIX_BYTES: usize = (DOFS * DOFS * WORD).next_multiple_of(16);
const VECTOR_BYTES: usize = (DOFS * WORD).next_multiple_of(16);
const COMPACT_BYTES: u32 = (MATRIX_BYTES + 2 * VECTOR_BYTES) as u32;
const PINNED_BYTES: u32 = COMPACT_BYTES + MATRIX_BYTES as u32;

/// The pinned ABI stages both indices and mass. A compact cubin declares
/// the space for the mass tile and vectors without the index tile.
pub(crate) fn shared_bytes(driver: &CudaDriver, module: CUmodule) -> Result<u32> {
    let (symbol, size) = match driver.module_global(module, "SonicInertiaCompactBytes") {
        Ok(symbol) => symbol,
        Err(CudaError::ToolFailed {
            code: CUDA_ERROR_NOT_FOUND,
            ..
        }) => return Ok(PINNED_BYTES),
        Err(error) => return Err(error.into()),
    };
    let mut buffer = [0; size_of::<u32>()];
    if size != buffer.len() {
        return Err("malformed compact inertia tile descriptor".into());
    }
    driver.copy_bytes_d2h(&mut buffer, symbol)?;
    let bytes = u32::from_le_bytes(buffer);
    if bytes != COMPACT_BYTES {
        return Err(format!("unexpected compact inertia tile size {bytes}").into());
    }
    println!("Compact inertia gather: {bytes} shared bytes per block");
    Ok(bytes)
}

pub(crate) struct InertiaAbi {
    tile_start: CUdeviceptr,
    offsets: CUdeviceptr,
}

pub(crate) struct Solve {
    pub(crate) gather: CUdeviceptr,
    pub(crate) mass: CUdeviceptr,
    pub(crate) rhs: CUdeviceptr,
    pub(crate) output: CUdeviceptr,
}

impl InertiaAbi {
    pub(crate) fn new(driver: &CudaDriver) -> Result<Self> {
        let tile_start = driver.alloc_bytes(WORD)?;
        let offsets = driver.alloc_bytes(WORD * DOFS)?;
        driver.copy_bytes_h2d(tile_start, &[0; WORD])?;
        driver.copy_bytes_h2d(offsets, &[0; WORD * DOFS])?;
        Ok(Self {
            tile_start,
            offsets,
        })
    }

    pub(crate) fn arguments(
        &self,
        worlds: usize,
        solve: Solve,
        factor: Option<(CUdeviceptr, usize)>,
    ) -> Vec<Arg> {
        let flat = |data, cells| warp_abi::contiguous(data, WORD, &[cells]);
        let rows = |data, columns| warp_abi::contiguous(data, WORD, &[worlds, columns]);
        let unused = || warp_abi::contiguous(0, WORD, &[]);
        vec![
            warp_abi::domain(&[worlds, 1], LANES as usize),
            unused(),
            flat(self.offsets, DOFS),
            rows(solve.mass, MASS),
            unused(),
            flat(solve.gather, DOFS * DOFS),
            flat(self.tile_start, 1),
            rows(solve.rhs, DOFS),
            rows(solve.output, DOFS),
            factor.map_or_else(unused, |(data, columns)| rows(data, columns)),
        ]
    }
}
