// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Rediscover an algorithm by configuration, never by deserializing
//! vendor-private descriptors or assuming a stable heuristic order.

mod ffi;

use super::{
    Ptr, Result,
    blas::{BF16, BYTES, COMPUTE_32F, Destroy, Handle, Init, Matrix, check, geometry::Geometry},
};
pub(super) use ffi::Api;
use ffi::{Algorithm, Candidate, Owned};
use rumoca_exec_cuda::CUstream;
use std::collections::BTreeSet;

const LIMIT: usize = 64;
const FP32_WORKSPACE: u32 = 2;
const BF16_FP32: u64 = (2 << 16) | (2 << 8);
const PRECISION_MASK: u64 = 0xffff00;

#[derive(Clone, Copy)]
pub(crate) struct Choice {
    shape: Geometry,
    pub(super) config: [u32; 9],
    pub(super) algo: Algorithm,
    pub workspace: usize,
    pub waves: f32,
}

impl Choice {
    pub(crate) fn label(self) -> String {
        self.config.map(|value| value.to_string()).join("-")
    }

    pub(crate) fn split(self) -> u32 {
        self.config[2].max(1)
    }

    pub(crate) fn tile(self) -> u32 {
        self.config[1]
    }
}

pub(crate) struct Options<'a> {
    api: &'a Api,
    desc: Owned<'a>,
    a: Owned<'a>,
    b: Owned<'a>,
    out: Owned<'a>,
    shape: Geometry,
    alignment: [u32; 4],
}

fn valid_reduction(split: u32, scheme: u32, parallel: bool) -> bool {
    (split <= 1 && scheme == 0) || (parallel && split > 1 && scheme == FP32_WORKSPACE)
}

fn available(have: [u32; 4], need: [u32; 4]) -> bool {
    have.into_iter()
        .zip(need)
        .all(|(addr, req)| req.is_power_of_two() && addr >= req)
}

impl<'a> Options<'a> {
    pub(crate) fn new(api: &'a Api, product: [Matrix; 3]) -> Result<Self> {
        let shape = Geometry::check(product)?;
        let [a, b, out] = product;
        let [x, y, z] = shape.alignments;
        // C^T = B^T A^T. Swapping the operands includes both their
        // operation flags and the address-alignment constraints.
        Ok(Self {
            api,
            desc: api.operation(b.transposed, a.transposed)?,
            a: api.layout(b.rows, b.cols)?,
            b: api.layout(a.rows, a.cols)?,
            out: api.layout(out.rows, out.cols)?,
            shape,
            alignment: [y, x, z, z],
        })
    }

    pub(crate) fn query(&self, parallel: bool) -> Result<Vec<Choice>> {
        let pref = self.api.preference(self.alignment, BYTES)?;
        let mut candidates = [Candidate::default(); LIMIT];
        let mut count = 0;
        // SAFETY: descriptors are owned and the output slice has LIMIT entries.
        let result = unsafe {
            (self.api.query)(
                self.api.handle,
                self.desc.raw,
                self.a.raw,
                self.b.raw,
                self.out.raw,
                self.out.raw,
                pref.raw,
                LIMIT as i32,
                candidates.as_mut_ptr(),
                &mut count,
            )
        };
        // CUBLAS_STATUS_NOT_SUPPORTED leaves the regular GEMM path available.
        if result == 15 {
            return Ok(Vec::new());
        }
        check(result, "Lt query")?;
        let mut seen = BTreeSet::new();
        let mut valid = Vec::new();
        for candidate in candidates
            .get(..usize::try_from(count)?)
            .ok_or("bad algorithm count")?
        {
            if candidate.status != 0 {
                continue;
            }
            if let Some(option) = self.admit(candidate.algo, parallel)?
                && seen.insert(option.config)
            {
                valid.push(option);
            }
        }
        Ok(valid)
    }

    pub(super) fn admit(&self, algo: Algorithm, parallel: bool) -> Result<Option<Choice>> {
        let mut config = [0; 9];
        for (key, attribute) in (0..).zip(&mut config) {
            *attribute = self.api.config(&algo, key)?;
        }
        let (flags, alignment) = self.api.capabilities(&algo)?;
        if flags & PRECISION_MASK != BF16_FP32
            || !available(self.alignment, alignment)
            || !valid_reduction(config[2], config[3], parallel)
        {
            return Ok(None);
        }
        let mut verified = Candidate::default();
        // SAFETY: use only a library-created descriptor for this exact
        // product, whose shape, strides and operation stay unchanged.
        let state = unsafe {
            (self.api.validate)(
                self.api.handle,
                self.desc.raw,
                self.a.raw,
                self.b.raw,
                self.out.raw,
                self.out.raw,
                &algo,
                &mut verified,
            )
        };
        if state != 0
            || verified.status != 0
            || verified.workspace > BYTES
            || !verified.waves.is_finite()
            || verified.waves < 0.
        {
            return Ok(None);
        }
        Ok(Some(Choice {
            shape: self.shape,
            config,
            algo,
            workspace: verified.workspace,
            waves: verified.waves,
        }))
    }

    /// Caller keeps the device allocations and the private aligned workspace
    /// live and disjoint through completion. No concurrent workspace users.
    pub(crate) unsafe fn launch(
        &self,
        stream: CUstream,
        product: [Matrix; 3],
        choice: Choice,
        scratch: Ptr,
    ) -> Result<()> {
        if choice.shape != self.shape
            || Geometry::check(product)? != self.shape
            || scratch == 0
            || !scratch.is_multiple_of(256)
        {
            return Err("invalid matrix or workspace binding".into());
        }
        let [a, b, c] = product;
        // SAFETY: descriptors exactly match the original checked product.
        // Alpha and beta are host scalars copied during submission.
        check(
            unsafe {
                (self.api.multiply)(
                    self.api.handle,
                    self.desc.raw,
                    &1.,
                    b.data as Handle,
                    self.a.raw,
                    a.data as Handle,
                    self.b.raw,
                    &0.,
                    c.data as Handle,
                    self.out.raw,
                    c.data as Handle,
                    self.out.raw,
                    &choice.algo,
                    scratch as Handle,
                    BYTES,
                    stream.as_raw(),
                )
            },
            "Lt BF16 product",
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_the_parallel_search_admits_a_full_precision_split() {
        for split in 0..=8 {
            for scheme in 0..=7 {
                assert_eq!(
                    valid_reduction(split, scheme, false),
                    split <= 1 && scheme == 0
                );
                assert_eq!(
                    valid_reduction(split, scheme, true),
                    (split <= 1 && scheme == 0) || (split >= 2 && scheme == 2)
                );
            }
        }
    }

    #[test]
    fn every_pointer_must_meet_the_reported_alignment() {
        let available_bytes = [16, 2, 256, 256];
        assert!(available(available_bytes, [4, 2, 16, 256]));
        for bad in [
            [16, 4, 4, 4],
            [4, 2, 512, 2],
            [4, 2, 4, 512],
            [0, 1, 1, 1],
            [3, 1, 1, 1],
        ] {
            assert!(!available(available_bytes, bad));
        }
    }
}
