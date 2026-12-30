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

const DEFAULT_SEED: u32 = 42;
const DRAWS: u32 = STEPS as u32;
const MINIBATCH_DRAWS: u32 = (EPOCHS * MINIBATCHES) as u32;
const TILE: u32 = 1024;
const _: () = assert!(MAX_LIVE_WORLDS * DRAWS < (1 << 18));

pub(super) struct Sampler {
    seed: u32,
    pub(super) updates: u32,
    pub(super) seed_only: bool,
    plan: Plan,
    noise: CUfunction,
    shuffle: CUfunction,
    merge: Option<(CUfunction, CUfunction)>,
    witness: Option<Witness>,
}

impl Sampler {
    pub(super) fn native(
        driver: &CudaDriver,
        build: &Path,
        worlds: u32,
        actions: u32,
        seed: u32,
    ) -> Result<Self> {
        let mut sampler = Self::new(driver, build, 1, worlds as usize, None, true, Some(seed))?;
        sampler.plan = Plan::for_actions(worlds, driver.thread_capacity_blocks(THREADS)?, actions);
        Ok(sampler)
    }

    pub(super) fn new(
        driver: &CudaDriver,
        build: &Path,
        updates: u32,
        worlds: usize,
        witness: Option<&Path>,
        seed_only: bool,
        stream_seed: Option<u32>,
    ) -> Result<Self> {
        let limit = if seed_only {
            MAX_LIVE_WORLDS as usize
        } else {
            32
        };
        if !(1..=41).contains(&updates) || !(1..=limit).contains(&worlds) {
            return Err("unsupported MJLab sampling dimensions".into());
        }
        let plan = Plan::new(worlds as u32, driver.thread_capacity_blocks(THREADS)?);
        let witness = witness
            .map(|dir| Witness::load(dir, &plan, updates))
            .transpose()?;
        let seed = witness.as_ref().and_then(|w| w.initial_seed);
        if seed.is_some() && !seed_only {
            return Err("explicitly seeded learner captures require live worlds".into());
        }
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
            seed: seed.or(stream_seed).unwrap_or(DEFAULT_SEED),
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
        if update >= self.updates {
            return Err("unexpected live sample dimensions or update".into());
        }
        self.fill_at(rollout, self.plan.base(update))
    }

    pub(super) fn remaining_updates(&self, offset: u32) -> u32 {
        (u32::MAX - offset) / self.plan.base(1)
    }

    pub(super) fn draw(&self, rollout: &Rollout<'_>, offset: u32) -> Result<u32> {
        let next = offset
            .checked_add(self.plan.base(1))
            .ok_or("Philox offset overflow")?;
        if !offset.is_multiple_of(4) {
            return Err("expected a complete Philox vector boundary".into());
        }
        self.fill_at(rollout, offset)?;
        Ok(next)
    }

    fn fill_at(&self, rollout: &Rollout<'_>, offset: u32) -> Result<()> {
        let driver = rollout.noise.driver;
        let count = DRAWS * rollout.worlds;
        if count != self.plan.rows {
            return Err("unexpected live sample dimensions".into());
        }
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
            &[self.seed, offset, rollout.worlds * rollout.layout.actions],
        )?;
        launch(
            driver,
            self.shuffle,
            CUstream::null(),
            1,
            THREADS,
            &[&rollout.permutation],
            &[self.seed, self.plan.keys_at(offset), count, self.plan.bits],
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
        let width = rollout.worlds * rollout.layout.actions;
        let stream = CUstream::null();
        launch(
            driver,
            self.noise,
            stream,
            self.plan.noise_blocks(),
            THREADS,
            &[&rollout.noise],
            &[self.seed, offset, width, DRAWS, self.plan.noise_words()],
        )?;
        launch(
            driver,
            self.shuffle,
            stream,
            count.div_ceil(TILE),
            THREADS,
            &[a],
            &[
                self.seed,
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
            &[count, self.seed, self.plan.ties_at(offset)],
        )
    }

    pub(super) fn ordered_capture(&self, index: u32, atomic: bool) -> Option<PathBuf> {
        self.witness
            .as_ref()
            .filter(|w| w.mode == Comparison::Physics && !atomic)
            .map(|w| w.root.join(format!("update-{:03}", index + 1)))
    }

    pub(super) fn records_own_trajectory(&self) -> bool {
        self.seed_only && self.witness.is_none()
    }

    pub(super) fn learner_inputs(&self) -> Option<&Path> {
        self.witness
            .as_ref()
            .filter(|w| w.mode == Comparison::Learner)
            .map(|w| w.root.as_path())
    }

    pub(super) fn initial_weights(&self) -> Option<PathBuf> {
        let witness = self.witness.as_ref()?;
        witness.initial_seed.map(|_| witness.root.join("initial"))
    }

    pub(super) fn restore_inputs(&self, rollout: &Rollout<'_>, update: u32) -> Result<PathBuf> {
        let reference = self
            .witness
            .as_ref()
            .filter(|w| w.mode == Comparison::Learner)
            .ok_or("missing recorded learner inputs")?;
        let dir = reference.root.join(format!("update-{:03}", update + 1));
        if fs::read(dir.join("worlds.bin"))? != rollout.worlds.to_le_bytes() {
            return Err("inconsistent recorded learner width".into());
        }
        rollout.observations.load(&dir, "observations")?;
        for (dest, source) in [
            (&rollout.rewards, &reference.rewards),
            (&rollout.dones, &reference.dones),
        ] {
            let start = update as usize * dest.count;
            let values = source
                .get(start..start + dest.count)
                .ok_or("incomplete recorded rewards or dones")?;
            dest.driver.copy_h2d(dest.data, values)?;
        }
        self.fill(rollout, update)?;
        Ok(dir)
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

#[derive(Debug, Eq, PartialEq)]
enum Comparison {
    Sampling,
    Learner,
    Physics,
}

impl Comparison {
    fn physics_groups(&self, worlds: u32, marker: &[u8]) -> Result<u32> {
        let width = u32::from_le_bytes(marker.try_into()?);
        if *self != Self::Physics || width == 0 || width >= worlds || !worlds.is_multiple_of(width)
        {
            return Err("invalid physics batch in MJLab deterministic capture".into());
        }
        Ok(worlds / width)
    }

    fn select(mode: &[u8], initial: bool, observations: bool) -> Result<Self> {
        match (mode, initial, observations) {
            ([1], false, false) => Ok(Self::Physics),
            ([0], true, true) => Ok(Self::Learner),
            // Older sampling captures have neither initial parameters nor observations.
            ([0], false, false) => Ok(Self::Sampling),
            _ => Err("incomplete or ambiguous MJLab sampling capture".into()),
        }
    }
}

struct Witness {
    initial_seed: Option<u32>,
    root: PathBuf,
    noise: Vec<f32>,
    permutation: Vec<u8>,
    rewards: Vec<f32>,
    dones: Vec<f32>,
    mode: Comparison,
}

impl Witness {
    fn load(dir: &Path, plan: &Plan, updates: u32) -> Result<Self> {
        if dir.join("warp_control.bin").try_exists()? {
            return Err("partial Warp ordering controls are only for offline comparison".into());
        }
        let rows = plan.rows as usize * updates as usize;
        let worlds = plan.rows / DRAWS;
        let initial_seed = match fs::read(dir.join("seed.bin")) {
            Ok(bytes) => Some(u32::from_le_bytes(bytes.as_slice().try_into()?)),
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => None,
            Err(e) => return Err(e.into()),
        };
        plan.verify(
            &fs::read(dir.join("states.bin"))?,
            updates,
            initial_seed.unwrap_or(DEFAULT_SEED),
        )?;
        let permutation = fs::read(dir.join("permutation.bin"))?;
        let mode = fs::read(dir.join("deterministic.bin"))?;
        if fs::read(dir.join("worlds.bin"))? != worlds.to_le_bytes()
            || fs::read(dir.join("updates.bin"))? != updates.to_le_bytes()
            || permutation.len() != rows * 4
        {
            return Err("invalid MJLab sampling capture".into());
        }
        // A shared reset pose may come from a smaller checkpoint. The separate
        // sampling capture above always has the actual rollout width.
        let mode = Comparison::select(
            &mode,
            dir.join("initial").try_exists()?,
            dir.join("update-001/observations.bin").try_exists()?,
        )?;
        let batch = dir.join("physics_batch.bin");
        if batch.try_exists()? {
            let groups = mode.physics_groups(worlds, &fs::read(batch)?)?;
            println!(
                "Untimed MJLab reference used {groups} physics groups of {} worlds per tick and one {worlds}-world learner",
                worlds / groups
            );
        }
        if initial_seed.is_some() && mode != Comparison::Learner {
            return Err(
                "a seeded MJLab rollout needs its full initial policy and learner inputs".into(),
            );
        }
        let signals = |name| {
            if mode != Comparison::Sampling {
                super::verify::load(dir, name, rows)
            } else {
                Ok(Vec::new())
            }
        };
        Ok(Self {
            initial_seed,
            root: dir.to_path_buf(),
            noise: super::verify::load(dir, "noise", rows * ACTIONS as usize)?,
            permutation,
            rewards: signals("rewards")?,
            dones: signals("dones")?,
            mode,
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
        let signals = self.mode == Comparison::Physics && !atomic;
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
    use super::{Comparison, Result};

    #[test]
    fn physics_groups_require_a_complete_ordered_partition() -> Result<()> {
        let check = |mode: Comparison, width: u32| mode.physics_groups(8192, &width.to_le_bytes());
        assert_eq!(check(Comparison::Physics, 256)?, 32);
        for width in [0, 300, 8192, 16384] {
            assert!(check(Comparison::Physics, width).is_err());
        }
        assert!(check(Comparison::Learner, 256).is_err());
        assert!(check(Comparison::Sampling, 256).is_err());
        assert!(Comparison::Physics.physics_groups(8192, &[1]).is_err());
        Ok(())
    }

    #[test]
    fn incomplete_learner_captures_never_fall_back_to_sampling() -> Result<()> {
        assert_eq!(
            Comparison::select(&[0], false, false)?,
            Comparison::Sampling
        );
        assert_eq!(Comparison::select(&[0], true, true)?, Comparison::Learner);
        assert_eq!(Comparison::select(&[1], false, false)?, Comparison::Physics);
        assert!(Comparison::select(&[0], true, false).is_err());
        assert!(Comparison::select(&[0], false, true).is_err());
        assert!(Comparison::select(&[1], true, true).is_err());
        assert!(Comparison::select(&[2], false, false).is_err());
        Ok(())
    }
}
