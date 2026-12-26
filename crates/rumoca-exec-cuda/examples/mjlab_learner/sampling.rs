// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! ATen Philox stream layout for small batches and a scalable timing sampler.
//! The only random inputs consumed by the graph are generated on device.

use super::{
    Buffer, EPOCHS, MAX_LIVE_WORLDS, MINIBATCHES, Result, STEPS, launch,
    rollout::{ACTIONS, Rollout},
    update_checks::check_tensor,
};
use rumoca_exec_cuda::{CUfunction, CUstream, CudaDriver};
use std::{
    fs,
    path::{Path, PathBuf},
};

const SEED: u32 = 42;
const DRAWS: u32 = STEPS as u32;
const MINIBATCH_DRAWS: u32 = (EPOCHS * MINIBATCHES) as u32;
const TILE: u32 = 1024;
const _: () = assert!(MAX_LIVE_WORLDS * DRAWS < (1 << 18));

// Every CUDA distribution call in this shape range reserves four words
// per subsequence. RSL-RL also samples (and discards) a Gaussian at each
// optimizer step. The equal-key shuffle reserves another 'rows' words.
fn base_offset(rows: u32, update: u32) -> u32 {
    update * (4 * (DRAWS + 1 + MINIBATCH_DRAWS) + rows)
}

fn verify_offsets(states: &[u8], rows: u32, updates: u32) -> Result<()> {
    let calls = DRAWS + MINIBATCH_DRAWS;
    let (pairs, rest) = states.as_chunks::<16>();
    if !rest.is_empty() || pairs.len() != (calls * updates) as usize {
        return Err("incorrect number of MJLab RNG states".into());
    }
    for (i, pair) in pairs.iter().enumerate() {
        let call = i as u32 % calls;
        let shuffle = if call < DRAWS { 0 } else { 4 + rows };
        let offset = base_offset(rows, i as u32 / calls) + 4 * call + shuffle;
        let expected = [u64::from(SEED), u64::from(offset)].map(u64::to_le_bytes);
        if pair != expected.as_flattened() {
            return Err(format!("unexpected MJLab seed or Philox offset at draw {i}").into());
        }
    }
    Ok(())
}

// Match the collision budget of ATen's CUDA randperm (Randperm.cu).
fn key_bits(rows: u32) -> u32 {
    let n = f64::from(rows);
    (n - (6.0 * n * n + 1.0) / (12.0 * 0.9_f64.ln()))
        .log2()
        .ceil() as u32
}

pub(super) struct Sampler {
    pub(super) updates: u32,
    pub(super) seed_only: bool,
    noise: CUfunction,
    shuffle: CUfunction,
    merge: Option<(CUfunction, CUfunction)>,
    witness: Option<Witness>,
}

impl Sampler {
    pub(super) fn new(
        driver: &CudaDriver,
        build: &Path,
        updates: u32,
        worlds: usize,
        witness: Option<&Path>,
        seed_only: bool,
    ) -> Result<Self> {
        let limit = if seed_only {
            MAX_LIVE_WORLDS as usize
        } else {
            32
        };
        if !(1..=41).contains(&updates) || !(4..=limit).contains(&worlds) {
            return Err("unsupported MJLab sampling dimensions".into());
        }
        let module = driver.load_cubin(&build.join("mlp_sampling.cubin"))?;
        let (noise, shuffle, merge) = if worlds > 32 {
            (
                "mlp_noise_grid",
                "mlp_shuffle_tiles",
                Some((
                    driver.get_function(module, "mlp_shuffle_merge")?,
                    driver.get_function(module, "mlp_shuffle_ids")?,
                )),
            )
        } else {
            ("mlp_noise", "mlp_permutation", None)
        };
        Ok(Self {
            updates,
            seed_only,
            noise: driver.get_function(module, noise)?,
            shuffle: driver.get_function(module, shuffle)?,
            merge,
            witness: witness
                .map(|dir| Witness::load(dir, worlds, updates))
                .transpose()?,
        })
    }

    pub(super) fn fill(&self, rollout: &Rollout<'_>, update: u32) -> Result<()> {
        let driver = rollout.noise.driver;
        let count = DRAWS * rollout.worlds;
        let offset = base_offset(count, update);
        if let Some((merge, ids)) = self.merge {
            return self.fill_live(rollout, offset, count, merge, ids);
        }
        launch(
            driver,
            self.noise,
            CUstream::null(),
            DRAWS,
            256,
            &[&rollout.noise],
            &[SEED, offset, rollout.worlds * ACTIONS],
        )?;
        launch(
            driver,
            self.shuffle,
            CUstream::null(),
            1,
            256,
            &[&rollout.permutation],
            &[SEED, offset + 4 * DRAWS, count, key_bits(count)],
        )
    }

    fn fill_live(
        &self,
        rollout: &Rollout<'_>,
        offset: u32,
        count: u32,
        merge: CUfunction,
        ids: CUfunction,
    ) -> Result<()> {
        let driver = rollout.noise.driver;
        let [a, b] = rollout
            .shuffle_scratch
            .as_ref()
            .ok_or("missing live shuffle workspace")?;
        let width = rollout.worlds * ACTIONS;
        let stream = CUstream::null();
        launch(
            driver,
            self.noise,
            stream,
            DRAWS * width.div_ceil(256),
            256,
            &[&rollout.noise],
            &[SEED, offset, width, DRAWS],
        )?;
        launch(
            driver,
            self.shuffle,
            stream,
            count.div_ceil(TILE),
            256,
            &[a],
            &[SEED, offset + 4 * DRAWS, count],
        )?;
        let grid = count.div_ceil(256);
        let (mut source, mut target) = (a, b);
        let mut span = TILE;
        while span < count {
            launch(
                driver,
                merge,
                stream,
                grid,
                256,
                &[source, target],
                &[count, span],
            )?;
            (source, target) = (target, source);
            span *= 2;
        }
        launch(
            driver,
            ids,
            stream,
            grid,
            256,
            &[source, &rollout.permutation],
            &[count],
        )
    }

    pub(super) fn ordered_capture(&self, index: u32, atomic: bool) -> Option<PathBuf> {
        self.witness
            .as_ref()
            .filter(|w| w.ordered && !atomic)
            .map(|w| w.root.join(format!("update-{:03}", index + 1)))
    }

    pub(super) fn final_capture(&self, worlds: usize, atomic: bool) -> Option<(PathBuf, &[f32])> {
        let dir = self.ordered_capture(self.updates - 1, atomic)?;
        let flags = &self.witness.as_ref()?.dones;
        Some((dir, &flags[flags.len() - worlds..]))
    }

    pub(super) fn check(
        &self,
        rollout: &Rollout<'_>,
        update: u32,
        capture: &Path,
        atomic: bool,
    ) -> Result<()> {
        if self.seed_only {
            return rollout.audit_permutation();
        }
        if update == 0 {
            let dir = capture.join("rollout");
            rollout.noise.verify(&dir, "noise")?;
            permutation(
                &rollout.permutation,
                &fs::read(dir.join("permutation.bin"))?,
            )?;
        }
        if let Some(witness) = &self.witness {
            witness.check(rollout, update as usize, atomic)?;
        }
        Ok(())
    }
}

fn permutation(buffer: &Buffer<'_>, expected: &[u8]) -> Result<()> {
    let mut actual = vec![0u8; buffer.count * 4];
    buffer.driver.copy_bytes_d2h(&mut actual, buffer.data)?;
    if actual != expected {
        return Err("device shuffle differs from torch.randperm".into());
    }
    Ok(())
}

struct Witness {
    root: PathBuf,
    noise: Vec<f32>,
    permutation: Vec<u8>,
    rewards: Vec<f32>,
    dones: Vec<f32>,
    ordered: bool,
}

impl Witness {
    fn load(dir: &Path, worlds: usize, updates: u32) -> Result<Self> {
        let rows = worlds * STEPS * updates as usize;
        verify_offsets(
            &fs::read(dir.join("states.bin"))?,
            (worlds * STEPS) as u32,
            updates,
        )?;
        let permutation = fs::read(dir.join("permutation.bin"))?;
        let mode = fs::read(dir.join("deterministic.bin"))?;
        if fs::read(dir.join("worlds.bin"))? != (worlds as u32).to_le_bytes()
            || fs::read(dir.join("updates.bin"))? != updates.to_le_bytes()
            || permutation.len() != rows * 4
            || !matches!(mode.as_slice(), [0] | [1])
        {
            return Err("invalid MJLab sampling capture".into());
        }
        Ok(Self {
            root: dir.to_path_buf(),
            noise: super::verify::load(dir, "noise", rows * ACTIONS as usize)?,
            permutation,
            rewards: super::verify::load(dir, "rewards", rows)?,
            dones: super::verify::load(dir, "dones", rows)?,
            ordered: mode == [1],
        })
    }

    fn check(&self, rollout: &Rollout<'_>, i: usize, atomic: bool) -> Result<()> {
        let size = rollout.permutation.count * 4;
        permutation(
            &rollout.permutation,
            &self.permutation[i * size..(i + 1) * size],
        )?;
        let compare = |name: &str, tensor: &Buffer<'_>, data: &[f32]| -> Result<()> {
            let n = tensor.count;
            let mut actual = vec![0.0; n];
            tensor.driver.copy_d2h(&mut actual, tensor.data)?;
            check_tensor(
                Path::new(&format!("update {} {name}", i + 1)),
                &actual,
                &data[i * n..(i + 1) * n],
            )
        };
        compare("noise", &rollout.noise, &self.noise)?;
        let signals = self.ordered && !atomic;
        if signals {
            compare("dones", &rollout.dones, &self.dones)?;
            compare("rewards", &rollout.rewards, &self.rewards)?;
        }
        println!(
            "MJLab update {}: Gaussian draws and shuffle exact, ordered rewards and dones checked={signals}",
            i + 1
        );
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reserve_every_rsl_draw_and_collision_shuffle() {
        assert_eq!(base_offset(96, 0), 0);
        assert_eq!(base_offset(96, 1), 276);
        assert_eq!(base_offset(768, 2), 1896);
        assert_eq!(key_bits(96), 16);
        assert_eq!(key_bits(768), 22);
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
        assert!(verify_offsets(&states, 96, 2).is_ok());
        assert!(verify_offsets(&states, 768, 2).is_err());
        assert!(verify_offsets(&states[1..], 96, 2).is_err());
        states[16 * 43 + 8] ^= 4;
        assert!(verify_offsets(&states, 96, 2).is_err());
    }
}
