// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! CUDA distribution geometry and per-subsequence Philox consumption for
//! ATen DistributionTemplates.h and Randperm.cu at PyTorch 08187d9e0fba.

use super::{ACTIONS, DRAWS, MINIBATCH_DRAWS, MINIBATCHES, Result};

pub(super) const THREADS: u32 = 256;

struct Draw {
    blocks: u32,
    words: u32,
}

impl Draw {
    fn new(elements: u32, components: u32, capacity: u32) -> Self {
        let blocks = elements.div_ceil(THREADS).min(capacity);
        let vectors = elements.div_ceil(THREADS * blocks * components);
        Self {
            blocks,
            words: 4 * vectors,
        }
    }
}

pub(super) struct Plan {
    pub(super) rows: u32,
    pub(super) bits: u32,
    noise: Draw,
    keys: Draw,
    minibatch: Draw,
}

impl Plan {
    pub(super) fn new(worlds: u32, capacity: u32) -> Self {
        Self::for_actions(worlds, capacity, ACTIONS)
    }

    pub(super) fn for_actions(worlds: u32, capacity: u32, actions: u32) -> Self {
        let rows = worlds * DRAWS;
        let n = f64::from(rows);
        let bits = (n - (6.0 * n * n + 1.0) / (12.0 * 0.9_f64.ln()))
            .log2()
            .ceil() as u32;
        Self {
            rows,
            bits,
            noise: Draw::new(worlds * actions, 4, capacity),
            keys: Draw::new(rows, 2, capacity),
            minibatch: Draw::new(rows / MINIBATCHES as u32 * actions, 4, capacity),
        }
    }

    pub(super) fn noise_blocks(&self) -> u32 {
        self.noise.blocks * DRAWS
    }

    pub(super) fn noise_words(&self) -> u32 {
        self.noise.words
    }

    pub(super) fn key_stride(&self) -> u32 {
        self.keys.blocks * THREADS
    }

    pub(super) fn keys_at(&self, base: u32) -> u32 {
        base + DRAWS * self.noise.words
    }

    pub(super) fn ties_at(&self, base: u32) -> u32 {
        self.keys_at(base) + self.keys.words
    }

    // randperm reserves one word per row for tie-breaking even without
    // duplicates. PPO samples an unused action during each minibatch.
    pub(super) fn base(&self, update: u32) -> u32 {
        update * (self.ties_at(0) + self.rows + MINIBATCH_DRAWS * self.minibatch.words)
    }

    fn offset(&self, update: u32, call: u32) -> u32 {
        let base = self.base(update);
        if call < DRAWS {
            base + call * self.noise.words
        } else {
            self.ties_at(base) + self.rows + (call - DRAWS) * self.minibatch.words
        }
    }

    pub(super) fn verify(&self, states: &[u8], updates: u32, seed: u32) -> Result<()> {
        let calls = DRAWS + MINIBATCH_DRAWS;
        let (pairs, rest) = states.as_chunks::<16>();
        if !rest.is_empty() || pairs.len() != (calls * updates) as usize {
            return Err("incorrect number of MJLab RNG states".into());
        }
        for (i, pair) in pairs.iter().enumerate() {
            let offset = self.offset(i as u32 / calls, i as u32 % calls);
            let expected = [u64::from(seed), u64::from(offset)].map(u64::to_le_bytes);
            if pair != expected.as_flattened() {
                return Err(format!("unexpected MJLab seed or Philox offset at draw {i}, expected {seed} and {offset}").into());
            }
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const AMPERE_BLOCKS: u32 = 82 * (1536 / THREADS);

    #[test]
    fn actor_width_also_selects_minibatch_philox_consumption() {
        let plan = Plan::for_actions(6144, AMPERE_BLOCKS, 15);
        assert_eq!(plan.noise_words(), 4);
        assert_eq!(plan.keys_at(0), 24 * 4);
        assert_eq!(plan.ties_at(0), 24 * 4 + 4);
        assert_eq!(plan.base(1), 24 * 4 + 4 + 6144 * 24 + 20 * 8);
        assert_ne!(plan.base(1), Plan::new(6144, AMPERE_BLOCKS).base(1));
    }

    #[test]
    fn reserve_every_rsl_draw_and_collision_shuffle() {
        let four = Plan::new(4, AMPERE_BLOCKS);
        let thirty_two = Plan::new(32, AMPERE_BLOCKS);
        assert_eq!(four.base(0), 0);
        assert_eq!(four.base(1), 276);
        assert_eq!(thirty_two.base(2), 1896);
        assert_eq!(four.bits, 16);
        assert_eq!(thirty_two.bits, 22);
    }

    #[test]
    fn detect_drift_even_in_discarded_minibatch_draws() {
        let mut states = Vec::new();
        for base in [0u64, 276] {
            for offset in (0..96).step_by(4).chain((196..276).step_by(4)) {
                states.extend(42u64.to_le_bytes());
                states.extend((base + offset).to_le_bytes());
            }
        }
        let four = Plan::new(4, AMPERE_BLOCKS);
        assert!(four.verify(&states, 2, 42).is_ok());
        assert!(four.verify(&states, 2, 101).is_err());
        assert!(Plan::new(32, AMPERE_BLOCKS).verify(&states, 2, 42).is_err());
        assert!(four.verify(&states[1..], 2, 42).is_err());
        states[16 * 43 + 8] ^= 4;
        assert!(four.verify(&states, 2, 42).is_err());
    }

    #[test]
    fn cuda_grid_saturation_and_signed_key_boundary() {
        assert_eq!(Plan::new(1253, AMPERE_BLOCKS).bits, 32);
        assert_eq!(Plan::new(1254, AMPERE_BLOCKS).bits, 33);
        let full = Plan::new(8192, AMPERE_BLOCKS);
        assert_eq!(full.bits, 38);
        assert_eq!(full.key_stride(), 125952);
        assert_eq!(full.noise_blocks(), AMPERE_BLOCKS * DRAWS);
        assert_eq!(full.noise_words(), 4);
        assert_eq!(full.ties_at(0), 100);
        assert_eq!(full.offset(0, 24), 196708);
        assert_eq!(full.offset(0, 25), 196720);
        assert_eq!(full.base(1), 196948);
        let smaller = Plan::new(8192, 256);
        assert_eq!(smaller.ties_at(0), 104);
        assert_eq!(smaller.offset(0, 25), 196736);
    }
}
