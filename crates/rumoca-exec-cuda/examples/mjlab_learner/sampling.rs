// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! ATen Philox stream layout for both captured and live batches.
//! The only random inputs consumed by the graph are generated on device.

mod plan;

use super::{
    Buffer, EPOCHS, MAX_LIVE_WORLDS, MINIBATCHES, Result, STEPS, launch,
    rollout::{ACTIONS, Rollout},
    update_checks::check_tensor,
};
use plan::{Plan, THREADS};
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

pub(super) struct Sampler {
    pub(super) updates: u32,
    pub(super) seed_only: bool,
    plan: Plan,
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
        let plan = Plan::new(worlds as u32, driver.thread_capacity_blocks(THREADS)?);
        let witness = witness
            .map(|dir| Witness::load(dir, &plan, updates, seed_only))
            .transpose()?;
        let module = driver.load_cubin(&build.join("mlp_sampling.cubin"))?;
        let (noise, shuffle, merge) = if worlds > 32 {
            (
                "mlp_noise_strided",
                "mlp_shuffle_strided_tiles",
                Some((
                    driver.get_function(module, "mlp_shuffle_merge")?,
                    driver.get_function(module, "mlp_shuffle_runs")?,
                )),
            )
        } else {
            ("mlp_noise", "mlp_permutation", None)
        };
        Ok(Self {
            updates,
            seed_only,
            plan,
            noise: driver.get_function(module, noise)?,
            shuffle: driver.get_function(module, shuffle)?,
            merge,
            witness,
        })
    }

    pub(super) fn fill(&self, rollout: &Rollout<'_>, update: u32) -> Result<()> {
        let driver = rollout.noise.driver;
        let count = DRAWS * rollout.worlds;
        if count != self.plan.rows || update >= self.updates {
            return Err("unexpected live sample dimensions or update".into());
        }
        let offset = self.plan.base(update);
        if let Some((merge, ids)) = self.merge {
            return self.fill_live(rollout, offset, count, merge, ids);
        }
        launch(
            driver,
            self.noise,
            CUstream::null(),
            DRAWS,
            THREADS,
            &[&rollout.noise],
            &[SEED, offset, rollout.worlds * ACTIONS],
        )?;
        launch(
            driver,
            self.shuffle,
            CUstream::null(),
            1,
            THREADS,
            &[&rollout.permutation],
            &[SEED, self.plan.keys_at(offset), count, self.plan.bits],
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
            self.plan.noise_blocks(),
            THREADS,
            &[&rollout.noise],
            &[SEED, offset, width, DRAWS, self.plan.noise_words()],
        )?;
        launch(
            driver,
            self.shuffle,
            stream,
            count.div_ceil(TILE),
            THREADS,
            &[a],
            &[
                SEED,
                self.plan.keys_at(offset),
                count,
                self.plan.key_stride(),
                self.plan.bits,
            ],
        )?;
        let grid = count.div_ceil(THREADS);
        let (mut source, mut target) = (a, b);
        let mut span = TILE;
        while span < count {
            launch(
                driver,
                merge,
                stream,
                grid,
                THREADS,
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
            THREADS,
            &[source, &rollout.permutation],
            &[count, SEED, self.plan.ties_at(offset)],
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
            rollout.audit_permutation()?;
        } else if update == 0 {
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
    fn load(dir: &Path, plan: &Plan, updates: u32, seed_only: bool) -> Result<Self> {
        let rows = plan.rows as usize * updates as usize;
        let worlds = plan.rows / DRAWS;
        plan.verify(&fs::read(dir.join("states.bin"))?, updates)?;
        let permutation = fs::read(dir.join("permutation.bin"))?;
        let mode = fs::read(dir.join("deterministic.bin"))?;
        if fs::read(dir.join("worlds.bin"))? != worlds.to_le_bytes()
            || fs::read(dir.join("updates.bin"))? != updates.to_le_bytes()
            || permutation.len() != rows * 4
            || !matches!(mode.as_slice(), [0] | [1])
        {
            return Err("invalid MJLab sampling capture".into());
        }
        // The live launch uses a smaller policy checkpoint. Only the RNG
        // inputs are comparable to a sampling witness at the larger width.
        let ordered = !seed_only && mode == [1];
        let signals = |name| {
            if seed_only {
                Ok(Vec::new())
            } else {
                super::verify::load(dir, name, rows)
            }
        };
        Ok(Self {
            root: dir.to_path_buf(),
            noise: super::verify::load(dir, "noise", rows * ACTIONS as usize)?,
            permutation,
            rewards: signals("rewards")?,
            dones: signals("dones")?,
            ordered,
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
