// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Fuse the observation projection only for a compatible arithmetic
//! implementation selected by the reference GEMM. In particular the
//! same network may use tensor cores at its smaller inference width.

use super::{CUfunction, CUstream, CudaDriver, Linear, Result, launch_addresses};
use libloading::Library;
use rumoca_exec_cuda::CUdeviceptr;
use std::ffi::c_void;

const TILE: u32 = 64;
const IMPL_FLAGS: i32 = 15;
const SPLIT_K: i32 = 2;
const FMA: u64 = 1;
const ACCUMULATOR_32F: u64 = 2 << 8;
const INPUT_32F: u64 = 8 << 16;

type Attribute = unsafe extern "C" fn(*const [u64; 8], i32, *mut c_void, usize, *mut usize) -> i32;

// The capability and configuration calls have the same fixed C ABI.
// Fail closed on unknown implementations and older library versions.
fn attribute(
    lib: &Library,
    name: &[u8],
    algorithm: &[u64; 8],
    key: i32,
    bytes: usize,
) -> Option<u64> {
    let mut value = 0_u64;
    let mut written = 0;
    if bytes > size_of_val(&value) {
        return None;
    };
    // `algorithm` is the cuBLASLt heuristic selected for this launch. The
    // aligned word has room for either returned 32- or 64-bit attribute.
    let code = unsafe {
        let get = lib.get::<Attribute>(name).ok()?;
        get(
            algorithm,
            key,
            std::ptr::from_mut(&mut value).cast(),
            bytes,
            &mut written,
        )
    };
    (code == 0 && written == bytes).then_some(value)
}

fn supports_projection(lib: &Library, algorithm: &[u64; 8]) -> bool {
    let flags = attribute(
        lib,
        b"cublasLtMatmulAlgoCapGetAttribute",
        algorithm,
        IMPL_FLAGS,
        size_of::<u64>(),
    );
    let split = attribute(
        lib,
        b"cublasLtMatmulAlgoConfigGetAttribute",
        algorithm,
        SPLIT_K,
        size_of::<i32>(),
    );
    let split = split.map(|word| {
        let [a, b, c, d, ..] = word.to_ne_bytes();
        i32::from_ne_bytes([a, b, c, d])
    });
    compatible(flags, split)
}

fn grid(rows: u32, inputs: u32, outputs: u32) -> Option<u32> {
    let count = rows.checked_mul(outputs)?;
    (inputs == 32 && count > 0 && rows.is_multiple_of(TILE) && outputs.is_multiple_of(TILE))
        .then_some(count / (TILE * TILE))
}

fn compatible(flags: Option<u64>, split: Option<i32>) -> bool {
    flags == Some(FMA | ACCUMULATOR_32F | INPUT_32F) && split == Some(1)
}

pub(super) struct Projection<'a> {
    pub driver: &'a CudaDriver,
    pub kernel: CUfunction,
    pub activation: CUdeviceptr,
}

impl Projection<'_> {
    pub(super) fn try_launch(
        self,
        lib: &Library,
        algorithm: &[u64; 8],
        op: Linear,
        stream: CUstream,
    ) -> Result<bool> {
        let Some(blocks) = grid(op.rows, op.inputs, op.outputs) else {
            return Ok(false);
        };
        if !supports_projection(lib, algorithm) {
            return Ok(false);
        }
        launch_addresses(
            self.driver,
            self.kernel,
            stream,
            blocks,
            256,
            &[op.input, op.weight, op.bias, op.output, self.activation],
            &[op.outputs],
        )?;
        Ok(true)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn preserve_tensor_core_and_split_reduction_orders() {
        let fp32 = Some(FMA | ACCUMULATOR_32F | INPUT_32F);
        assert!(compatible(fp32, Some(1)));
        assert!(!compatible(None, Some(1)));
        assert!(!compatible(fp32, None));
        assert!(!compatible(fp32, Some(2)));
        assert!(!compatible(Some(2 | ACCUMULATOR_32F | (4 << 16)), Some(1)));
    }

    #[test]
    fn covers_only_complete_addressable_tiles() {
        assert_eq!(grid(24576, 32, 512), Some(3072));
        assert_eq!(grid(192, 32, 128), Some(6));
        for (r, x, c) in [
            (0, 32, 512),
            (64, 32, 0),
            (64, 31, 128),
            (63, 32, 64),
            (64, 32, 65),
            (1 << 28, 32, 64),
        ] {
            assert_eq!(grid(r, x, c), None);
        }
    }
}
