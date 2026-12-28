// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Resident IID samples and uniform permutations from the shared PPO sampler.
use super::{A, Kernel, Pool, Ptr, Result, U};

const BLOCK: u32 = 256;
const TILE: u32 = BLOCK * 4;
const MAX_ROWS: u32 = 1 << 18;

pub(super) struct Sampler {
    seed: u32,
    stream: u32,
    capacity: u32,
    work: [Ptr; 2],
}

impl Sampler {
    pub(super) fn new(pool: &mut Pool<'_>, capacity: u32, seed: u32) -> Result<Self> {
        if !(1..=MAX_ROWS).contains(&capacity) {
            return Err("shuffle rows exceed the 18-bit index field".into());
        }
        let size = 8 * capacity as usize;
        Ok(Self {
            seed,
            stream: 0,
            capacity,
            work: [pool.bytes(size)?, pool.bytes(size)?],
        })
    }

    // Reserve a separate Philox key per launch, including the variable-length
    // rejection loops. An odd stride is a permutation of all 32-bit keys.
    fn key(&mut self) -> Result<u32> {
        self.stream = self.stream.checked_add(1).ok_or("sample stream overflow")?;
        Ok(self
            .seed
            .wrapping_add(0x9e37_79b9u32.wrapping_mul(self.stream)))
    }

    pub(super) fn uniform(&mut self, k: &Kernel<'_>, dst: Ptr, n: u32) -> Result<()> {
        k.launch(
            "mlp_uniform",
            n.div_ceil(TILE),
            BLOCK,
            &[A(dst), U(self.key()?), U(0), U(n)],
        )
    }

    pub(super) fn normal(&mut self, k: &Kernel<'_>, dst: Ptr, n: u32) -> Result<()> {
        k.launch(
            "mlp_noise_strided",
            n.div_ceil(TILE),
            BLOCK,
            &[A(dst), U(self.key()?), U(0), U(n), U(1), U(4)],
        )
    }

    pub(super) fn sample(&mut self, k: &Kernel<'_>, dst: Ptr, n: u32, rows: u32) -> Result<()> {
        if rows == 0 {
            return Err("cannot sample an empty replay".into());
        }
        k.launch(
            "mlp_sample_rows",
            n.div_ceil(BLOCK),
            BLOCK,
            &[A(dst), U(self.key()?), U(0), U(n), U(rows)],
        )
    }

    pub(super) fn shuffle(&mut self, k: &Kernel<'_>, ids: Ptr) -> Result<()> {
        let n = self.capacity;
        let [mut from, mut to] = self.work;
        k.launch(
            "mlp_shuffle_strided_tiles",
            n.div_ceil(TILE),
            BLOCK,
            &[A(from), U(self.key()?), U(0), U(n), U(n), U(40)],
        )?;
        let mut span = TILE;
        while span < n {
            k.launch(
                "mlp_shuffle_merge",
                n.div_ceil(BLOCK),
                BLOCK,
                &[A(from), A(to), U(n), U(span)],
            )?;
            std::mem::swap(&mut from, &mut to);
            span *= 2;
        }
        k.launch(
            "mlp_shuffle_runs",
            n.div_ceil(BLOCK),
            BLOCK,
            &[A(from), A(ids), U(n), U(self.key()?), U(0)],
        )
    }
}
