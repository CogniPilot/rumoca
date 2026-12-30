// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Raw MJLab physics frames for a 24-decision rollout.

use super::seed::FIELDS;
use crate::{
    CUdeviceptr, CudaDriver, DOFS, Result, WORD,
    convergence::ITERATION_FLAGS,
    mjlab_learner::MAX_LIVE_WORLDS,
    resident::{BODIES, MASS_ENTRIES, MOTORS, QPOS},
    world_count,
};
use std::{
    fs::File,
    io::{Read, Seek, SeekFrom},
    path::Path,
};

const TICKS: usize = 96;

pub(super) const STAGES: [(&str, usize); 6] = [
    ("xpos", BODIES * 3),
    ("xquat", BODIES * 4),
    ("M", MASS_ENTRIES),
    ("qfrc_smooth", DOFS),
    ("qacc_smooth", DOFS),
    ("qfrc_constraint", DOFS),
];

pub(crate) struct Addresses {
    pub(crate) position: CUdeviceptr,
    pub(crate) velocity: CUdeviceptr,
    pub(crate) warmstart: CUdeviceptr,
    pub(crate) time: CUdeviceptr,
    pub(crate) controls: CUdeviceptr,
    pub(crate) iterations: CUdeviceptr,
    pub(crate) nefc: CUdeviceptr,
    pub(crate) overflow: CUdeviceptr,
    pub(crate) stages: [CUdeviceptr; 6],
    pub(crate) statuses: [(&'static str, CUdeviceptr); 4],
}

impl Addresses {
    pub(super) fn state(&self) -> [CUdeviceptr; 4] {
        [self.position, self.velocity, self.warmstart, self.time]
    }

    pub(super) fn clear(&self, driver: &CudaDriver) -> Result<()> {
        driver.copy_bytes_h2d(self.controls, &vec![0; world_count() * MOTORS * WORD])?;
        let clear = vec![0; world_count() * WORD];
        driver.copy_bytes_h2d(self.overflow, &clear)?;
        for (_, ptr) in self.statuses {
            driver.copy_bytes_h2d(ptr, &clear)?;
        }
        Ok(())
    }

    fn check_statuses(
        &self,
        driver: &CudaDriver,
        solver: Option<&[u8]>,
        errors: &mut Vec<String>,
    ) -> Result<()> {
        // These faults and the separate Euler overflow word accumulate until reset.
        let mut bytes = vec![0; world_count() * WORD];
        for (stage, ptr) in self
            .statuses
            .into_iter()
            .chain([("overflow", self.overflow)])
        {
            driver.copy_bytes_d2h(&mut bytes, ptr)?;
            if let Some(expected) = solver.filter(|_| stage == "solver") {
                errors.extend(
                    first_different_flag(expected, &bytes)
                        .map(|world| format!("solver iteration flags differ in world {world}")),
                );
            } else if let Some((world, status)) = first_fault(&bytes) {
                errors.push(format!(
                    "native {stage} status {status:#010x} in world {world}"
                ));
            }
        }
        Ok(())
    }
}

fn first_different_flag(expected: &[u8], observed: &[u8]) -> Option<usize> {
    expected
        .as_chunks::<WORD>()
        .0
        .iter()
        .zip(observed.as_chunks::<WORD>().0)
        .position(|(expected, observed)| expected != observed)
}

fn first_fault(bytes: &[u8]) -> Option<(usize, u32)> {
    unexpected_flags(bytes, 0)
}

fn unexpected_flags(bytes: &[u8], allowed: u32) -> Option<(usize, u32)> {
    bytes
        .as_chunks::<WORD>()
        .0
        .iter()
        .copied()
        .map(u32::from_le_bytes)
        .enumerate()
        .find(|&(_, status)| status & !allowed != 0)
}

pub(super) fn first_nonfinite(bytes: &[u8]) -> Option<usize> {
    bytes
        .as_chunks::<WORD>()
        .0
        .iter()
        .position(|word| !f32::from_le_bytes(*word).is_finite())
}

fn read(path: &Path, size: usize) -> Result<Vec<u8>> {
    let file = File::open(path).map_err(|e| format!("{}: {e}", path.display()))?;
    let mut bytes = Vec::with_capacity(size);
    file.take(size as u64 + 1).read_to_end(&mut bytes)?;
    if bytes.len() != size {
        return Err(format!("{}: expected exactly {size} bytes", path.display()).into());
    }
    Ok(bytes)
}

struct Field {
    name: &'static str,
    width: usize,
    integer: bool,
    bytes: Vec<u8>,
}

// Tick captures precede the environment reset. The learner observes the
// post-reset pose and zero controls only in the lanes that just terminated.
fn boundary_words(end: &[u8], reset: Option<&[u8]>, dones: &[f32]) -> Result<Vec<u8>> {
    if dones.is_empty()
        || end.len() < dones.len()
        || !end.len().is_multiple_of(dones.len())
        || reset.is_some_and(|start| start.len() != end.len())
    {
        return Err("invalid MJLab boundary dimensions".into());
    }
    let stride = end.len() / dones.len();
    let mut expected = end.to_vec();
    for (i, &done) in dones.iter().enumerate() {
        if done == 0.0 {
            continue;
        }
        if done != 1.0 {
            return Err("invalid termination flag".into());
        }
        let range = i * stride..(i + 1) * stride;
        match reset {
            Some(start) => expected[range.clone()].copy_from_slice(&start[range]),
            None => expected[range].fill(0),
        }
    }
    Ok(expected)
}

impl Field {
    // A timed run needs only the final state, even for a multi-gigabyte trace.
    fn last(root: &Path, name: &'static str, width: usize, frames: usize) -> Result<Self> {
        let stride = world_count() * width * WORD;
        let mut file = File::open(root.join(format!("{name}.bin")))?;
        let offset = file.seek(SeekFrom::End(-i64::try_from(stride)?))?;
        if offset != ((frames - 1) * stride) as u64 {
            return Err(format!("invalid MJLab frame count for {name}").into());
        }
        let mut bytes = vec![0; stride];
        file.read_exact(&mut bytes)?;
        if first_nonfinite(&bytes).is_some() {
            return Err(format!("nonfinite MJLab final {name}").into());
        }
        Ok(Self {
            name,
            width,
            integer: false,
            bytes,
        })
    }

    fn load(
        root: &Path,
        name: &'static str,
        width: usize,
        frames: usize,
        integer: bool,
    ) -> Result<Self> {
        let size = frames * world_count() * width * WORD;
        let bytes = read(&root.join(format!("{name}.bin")), size)?;
        if !integer && first_nonfinite(&bytes).is_some() {
            return Err(format!("nonfinite MJLab physics field {name}").into());
        }
        Ok(Self {
            name,
            width,
            integer,
            bytes,
        })
    }

    fn frame(&self, index: usize) -> &[u8] {
        let stride = world_count() * self.width * WORD;
        &self.bytes[index * stride..(index + 1) * stride]
    }

    fn value(&self, word: [u8; WORD]) -> String {
        if self.integer {
            return i32::from_le_bytes(word).to_string();
        }
        format!(
            "{:?} ({:#010x})",
            f32::from_le_bytes(word),
            u32::from_le_bytes(word)
        )
    }

    fn mismatch(&self, expected: &[u8], actual: &[u8]) -> Option<String> {
        let reference = expected.as_chunks::<WORD>().0;
        let mut differences = reference
            .iter()
            .zip(actual.as_chunks::<WORD>().0)
            .enumerate()
            .filter(|(_, (a, b))| a != b);
        let (index, (expected, actual)) = differences.next()?;
        Some(format!(
            "{}: {}/{} words differ, first world {} component {} MJLab {} native {}",
            self.name,
            1 + differences.count(),
            reference.len(),
            index / self.width,
            index % self.width,
            self.value(*expected),
            self.value(*actual)
        ))
    }

    fn check(
        &self,
        driver: &CudaDriver,
        address: CUdeviceptr,
        frame: usize,
        errors: &mut Vec<String>,
    ) -> Result<()> {
        let expected = self.frame(frame);
        let mut actual = vec![0; expected.len()];
        driver.copy_bytes_d2h(&mut actual, address)?;
        if let Some(error) = self.mismatch(expected, &actual) {
            errors.push(error);
        }
        Ok(())
    }

    fn audit_final(
        &self,
        driver: &CudaDriver,
        address: CUdeviceptr,
        atomic: bool,
        errors: &mut Vec<String>,
    ) -> Result<()> {
        let stride = world_count() * self.width * WORD;
        if !atomic {
            return self.check(driver, address, self.bytes.len() / stride - 1, errors);
        }
        let mut actual = vec![0; stride];
        driver.copy_bytes_d2h(&mut actual, address)?;
        if let Some(index) = first_nonfinite(&actual) {
            errors.push(format!(
                "nonfinite atomic {} at world {} component {}",
                self.name,
                index / self.width,
                index % self.width
            ));
        }
        Ok(())
    }
}

pub(super) struct Witness {
    pose: Vec<f32>,
    state: [Field; 4],
    controls: Field,
    stages: [Field; 6],
    diagnostics: [Field; 2],
    overflow: Field,
}

impl Witness {
    pub(super) fn load(capture: &Path) -> Result<Self> {
        let root = capture.join("physics");
        if read(&root.join("deterministic.bin"), 1)? != [1] {
            return Err("physics witness requires MJLab with Warp DeterminismType.ALL".into());
        }
        let worlds = world_count();
        if !(1..=MAX_LIVE_WORLDS as usize).contains(&worlds)
            || read(&capture.join("worlds.bin"), WORD)? != (worlds as u32).to_le_bytes()
        {
            return Err(format!("expected an MJLab capture of {worlds} worlds").into());
        }
        let state = |name, width| Field::load(&root, name, width, TICKS + 1, false);
        let counter = |name| Field::load(&root, name, 1, TICKS, true);
        let overflow = counter("overflow")?;
        // Preserve the no-overflow gate on small fixtures. Large rollouts
        // must reproduce both solver limit flags in every lane on every tick.
        let allowed = if worlds > 32 {
            ITERATION_FLAGS as u32
        } else {
            0
        };
        if let Some((index, flags)) = unexpected_flags(&overflow.bytes, allowed) {
            return Err(format!(
                "MJLab physics overflow {flags:#010x} at tick {}, world {}",
                index / worlds,
                index % worlds
            )
            .into());
        }
        let position = state("qpos", QPOS)?;
        let [xpos, xquat, mass, smooth_force, smooth_accel, constraint] =
            STAGES.map(|(name, width)| Field::load(&root, name, width, TICKS, false));
        let pose = position.frame(0).as_chunks::<WORD>().0[..QPOS]
            .iter()
            .copied()
            .map(f32::from_le_bytes)
            .collect();
        Ok(Self {
            pose,
            state: [
                position,
                state("qvel", DOFS)?,
                state("qacc_warmstart", DOFS)?,
                state("time", 1)?,
            ],
            controls: Field::load(&root, "ctrl", MOTORS, TICKS, false)?,
            stages: [
                xpos?,
                xquat?,
                mass?,
                smooth_force?,
                smooth_accel?,
                constraint?,
            ],
            diagnostics: [counter("solver_niter")?, counter("nefc")?],
            overflow,
        })
    }

    pub(super) fn pose(&self) -> &[f32] {
        &self.pose
    }

    pub(super) fn initial_frames(&self) -> [&[u8]; 4] {
        self.state.each_ref().map(|field| field.frame(0))
    }

    pub(super) fn check_start(&self, driver: &CudaDriver, addresses: &Addresses) -> Result<()> {
        let mut errors = Vec::new();
        for (field, ptr) in self.state.iter().zip(addresses.state()) {
            field.check(driver, ptr, 0, &mut errors)?;
        }
        report(0, errors)
    }

    fn set_state(&self, driver: &CudaDriver, addresses: &Addresses, frame: usize) -> Result<()> {
        for (field, ptr) in self.state.iter().zip(addresses.state()) {
            driver.copy_bytes_h2d(ptr, field.frame(frame))?;
        }
        Ok(())
    }

    pub(super) fn initialize(&self, driver: &CudaDriver, addresses: &Addresses) -> Result<()> {
        self.set_state(driver, addresses, 0)?;
        addresses.clear(driver)
    }

    pub(super) fn audit(
        &self,
        driver: &CudaDriver,
        addresses: &Addresses,
        atomic: bool,
    ) -> Result<()> {
        let mut errors = Vec::new();
        addresses.check_statuses(driver, None, &mut errors)?;
        for (field, ptr) in self.state.iter().zip(addresses.state()) {
            field.audit_final(driver, ptr, atomic, &mut errors)?;
        }
        self.controls
            .audit_final(driver, addresses.controls, atomic, &mut errors)?;
        report(TICKS - 1, errors)
    }

    pub(super) fn check_controls(
        &self,
        driver: &CudaDriver,
        addresses: &Addresses,
        tick: usize,
    ) -> Result<()> {
        if tick >= TICKS {
            return Err(format!("invalid MJLab physics tick {tick}").into());
        }
        let mut errors = Vec::new();
        self.controls
            .check(driver, addresses.controls, tick, &mut errors)?;
        report(tick, errors)
    }

    pub(super) fn check_boundary(
        capture: &Path,
        driver: &CudaDriver,
        addresses: &Addresses,
        initial: [&[u8]; 4],
        dones: &[f32],
    ) -> Result<()> {
        if dones.len() != world_count() {
            return Err("expected one termination flag per world".into());
        }
        let mut errors = Vec::new();
        let mut check = |field: &Field, ptr, expected: Vec<u8>| -> Result<()> {
            let mut actual = vec![0; expected.len()];
            driver.copy_bytes_d2h(&mut actual, ptr)?;
            if let Some(error) = field.mismatch(&expected, &actual) {
                errors.push(error);
            }
            Ok(())
        };
        let root = capture.join("physics");
        for (((name, width), first), ptr) in FIELDS.into_iter().zip(initial).zip(addresses.state())
        {
            let field = Field::last(&root, name, width, TICKS + 1)?;
            let expected = boundary_words(&field.bytes, Some(first), dones)?;
            check(&field, ptr, expected)?;
        }
        let controls = Field::last(&root, "ctrl", MOTORS, TICKS)?;
        let expected = boundary_words(&controls.bytes, None, dones)?;
        check(&controls, addresses.controls, expected)?;
        report(TICKS - 1, errors)
    }

    pub(super) fn after_tick(
        &self,
        driver: &CudaDriver,
        addresses: &Addresses,
        tick: usize,
        recorded: bool,
    ) -> Result<()> {
        if tick >= TICKS {
            return Err(format!("invalid MJLab physics tick {tick}").into());
        }
        // Only explicit recorded-state replay may overwrite the rollout state.
        if recorded {
            return self.set_state(driver, addresses, tick + 1);
        }
        let mut errors = Vec::new();
        addresses.check_statuses(driver, Some(self.overflow.frame(tick)), &mut errors)?;
        for (field, ptr) in self.stages.iter().zip(addresses.stages) {
            field.check(driver, ptr, tick, &mut errors)?;
        }
        for (field, ptr) in self.state.iter().zip(addresses.state()) {
            field.check(driver, ptr, tick + 1, &mut errors)?;
        }
        let counters = [addresses.iterations, addresses.nefc];
        for (field, ptr) in self.diagnostics.iter().zip(counters) {
            field.check(driver, ptr, tick, &mut errors)?;
        }
        report(tick, errors)
    }
}

fn report(tick: usize, errors: Vec<String>) -> Result<()> {
    if errors.is_empty() {
        return Ok(());
    }
    Err(format!("MJLab physics tick {tick}: {}", errors.join("; ")).into())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_finished_worlds_return_to_the_initial_pose_and_clear_controls() -> Result<()> {
        let start = [10, 20, 30, 40, 50, 60];
        let end = [1, 2, 3, 4, 5, 6];
        let dones = [0., 1., 0.];
        assert_eq!(
            boundary_words(&end, Some(&start), &dones)?,
            [1, 2, 30, 40, 5, 6]
        );
        assert_eq!(boundary_words(&end, None, &dones)?, [1, 2, 0, 0, 5, 6]);
        assert!(boundary_words(&end, None, &[f32::NAN]).is_err());
        assert!(boundary_words(&end, Some(&start[2..]), &dones).is_err());
        Ok(())
    }

    #[test]
    fn atomic_audit_rejects_nonfinite_components_but_accepts_finite_roundoff() {
        let samples = [0.0_f32, -0.0, f32::EPSILON, f32::MAX];
        assert_eq!(
            first_nonfinite(samples.map(f32::to_le_bytes).as_flattened()),
            None
        );
        for bad in [f32::NAN, f32::INFINITY, f32::NEG_INFINITY] {
            let mut invalid = samples;
            invalid[2] = bad;
            assert_eq!(
                first_nonfinite(invalid.map(f32::to_le_bytes).as_flattened()),
                Some(2)
            );
        }
    }

    #[test]
    fn verified_solver_limits_must_match_the_lane_and_the_flags() {
        let flags = [0u32, 1 << 9, 1 << 10].map(u32::to_le_bytes);
        let words = flags.as_flattened();
        let allowed = ITERATION_FLAGS as u32;
        assert_eq!(unexpected_flags(words, allowed), None);
        assert_eq!(first_different_flag(words, words), None);
        let mut observed = flags;
        observed.swap(1, 2);
        assert_eq!(
            first_different_flag(words, observed.as_flattened()),
            Some(1)
        );
        observed[2] = (allowed | 1).to_le_bytes();
        assert_eq!(
            unexpected_flags(observed.as_flattened(), allowed),
            Some((2, allowed | 1))
        );
    }

    #[test]
    fn iteration_limit_flags_in_later_worlds_fail_the_no_overflow_witness() {
        let mut flags = [0u32; 8];
        assert_eq!(
            first_fault(flags.map(u32::to_le_bytes).as_flattened()),
            None
        );
        flags[5] = 1 << 9;
        flags[7] = 1 << 10;
        assert_eq!(
            first_fault(flags.map(u32::to_le_bytes).as_flattened()),
            Some((5, 1 << 9))
        );
    }

    #[test]
    fn aggregates_all_mismatches_and_locates_signed_zero() {
        let field = Field {
            name: "qvel",
            width: 2,
            integer: false,
            bytes: Vec::new(),
        };
        let expected = [0; 4 * WORD];
        let mut actual = expected;
        assert!(field.mismatch(&expected, &actual).is_none());
        actual[2 * WORD..3 * WORD].copy_from_slice(&(-0.0_f32).to_le_bytes());
        actual[3 * WORD..].copy_from_slice(&1.0_f32.to_le_bytes());
        let message = field.mismatch(&expected, &actual).unwrap();
        assert!(message.contains("2/4 words differ, first world 1 component 0"));
        assert!(message.contains("0x80000000"));
    }
}
