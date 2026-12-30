// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A recorded interval owns independent primal inputs and outputs. The
//! backward sweep shares temporary cotangents between serial decisions.

use super::{Interval, Observation, Ptr, Result, Scene, Span};

const CHECKPOINT_ABI: u32 = 5;
const ROOT_BLOCK_ABI: u32 = 6;
const CONTACTS: usize = 64;
const CACHED_CONTACTS: usize = 8;
pub(crate) const TICK_WORDS: usize = Scene::ROBOT.tick_words();

const fn triangle(n: usize) -> usize {
    n * (n + 1) / 2
}

impl Scene {
    // Two factors, step output, dt, limit count and mask, and the contact
    // tickets, coefficients and cached geometry. SavedStep is 16-byte aligned.
    pub(crate) const fn tick_words(self) -> usize {
        self.words_for(CACHED_CONTACTS)
    }

    const fn words_for(self, retained: usize) -> usize {
        self.record_words(retained, triangle(self.velocity()))
    }

    const fn record_words(self, retained: usize, q_words: usize) -> usize {
        RecordLayout::new(self, retained, q_words).words()
    }
}

/// Locations in a SavedStep record. Two different factor layouts can have
/// equal aligned strides when they cache different numbers of contacts.
#[derive(Clone, Copy)]
pub(crate) struct RecordLayout {
    counters: usize,
    output_tail: usize,
    retained: usize,
}

impl RecordLayout {
    const fn new(scene: Scene, retained: usize, q_words: usize) -> Self {
        let factors = triangle(scene.velocity()) + q_words;
        let prefix = scene.state() + scene.velocity();
        Self {
            counters: factors + prefix,
            output_tail: scene.output() - prefix,
            retained,
        }
    }

    pub(crate) const fn counters(self) -> usize {
        self.counters
    }

    pub(crate) const fn active(self) -> usize {
        // The step duration follows the remaining output and precedes the limit masks.
        self.counters() + self.output_tail + 1
    }

    pub(crate) const fn words(self) -> usize {
        (self.active() + 2 + 2 * CONTACTS + 13 * self.retained).next_multiple_of(4)
    }
}

// The device resolves the saved physics data through a pointer slot. A
// resident graph can populate it once, an external caller can rebind it.
#[derive(Clone, Copy)]
pub(crate) struct Checkpoint {
    pub(crate) slot: Ptr,
    pub(crate) input: Ptr,
    pub(crate) output: Ptr,
    pub(crate) observation: Option<Observation>,
    pub(crate) status: Ptr,
}

// Different witness counts can give the two Q layouts the same stride.
// Require an exact root partition and witness prefix in the packed ABI.
fn root_layout(scene: Scene, bytes: &[u8]) -> Result<RecordLayout> {
    let tree = Scene::ROBOT.velocity();
    let extra = scene.velocity() - tree;
    if scene.roots() != 2 {
        return Err("root-block checkpoint needs a second free root".into());
    }
    for retained in 1..=CONTACTS {
        let layout = RecordLayout::new(scene, retained, triangle(tree) + triangle(extra));
        let expected = [
            ROOT_BLOCK_ABI,
            4 * layout.words() as u32,
            tree as u32,
            extra as u32,
            retained as u32,
        ]
        .map(u32::to_le_bytes);
        if bytes == expected.as_flattened() {
            return Ok(layout);
        }
    }
    Err("incompatible root-block checkpoint ABI".into())
}

pub(crate) fn checkpoint_words(scene: Scene, bytes: &[u8]) -> Result<usize> {
    Ok(record_layout(scene, bytes)?.words())
}

pub(crate) fn record_layout(scene: Scene, bytes: &[u8]) -> Result<RecordLayout> {
    if bytes.len() == 20 {
        return root_layout(scene, bytes);
    }
    // The inline prefix changes the aligned stride, while every variant
    // reserves the complete ticket table for uncached witnesses.
    for retained in 1..=CONTACTS {
        let layout = RecordLayout::new(scene, retained, triangle(scene.velocity()));
        let expected = [
            CHECKPOINT_ABI.to_le_bytes(),
            (4 * layout.words() as u32).to_le_bytes(),
        ];
        if bytes == expected.as_flattened() {
            return Ok(layout);
        }
    }
    Err("incompatible physics checkpoint ABI".into())
}

fn validate_layout(scene: Scene, bytes: &[u8]) -> Result<()> {
    if bytes.len() != 8 || checkpoint_words(scene, bytes)? != scene.tick_words() {
        return Err("checkpoint width requires variable-width storage".into());
    }
    Ok(())
}

/// A launch choice is also a calibration key. Only the joined implementation
/// can reserve additional shared memory for a residency ceiling.
#[derive(Clone, Copy, Debug, Default, Eq, Ord, PartialEq, PartialOrd, serde::Serialize)]
pub(crate) struct ReverseLaunch {
    span: Option<usize>,
    max_blocks_per_sm: u32,
}

impl ReverseLaunch {
    pub(crate) fn new(span: Option<usize>, max_blocks_per_sm: u32) -> Result<Self> {
        if max_blocks_per_sm > 32 || (max_blocks_per_sm != 0 && span.unwrap_or(0) == 0) {
            return Err(
                "reverse residency requires a joined span and at most 32 blocks per SM".into(),
            );
        }
        Ok(Self {
            span,
            max_blocks_per_sm,
        })
    }

    pub(crate) fn span(self) -> Option<usize> {
        self.span
    }

    pub(crate) fn max_blocks_per_sm(self) -> u32 {
        self.max_blocks_per_sm
    }
}

impl Interval<'_> {
    pub(crate) fn bind_checkpoint_layout(&mut self, launch: ReverseLaunch) -> Result<()> {
        self.bind_checkpoint(launch, validate_layout)
    }

    pub(crate) fn bind_checkpoint<T>(
        &mut self,
        launch: ReverseLaunch,
        read_layout: fn(Scene, &[u8]) -> Result<T>,
    ) -> Result<T> {
        let layout = read_layout(self.scene, &self.header()?)?;
        self.apply_launch(launch)?;
        Ok(layout)
    }

    fn header(&self) -> Result<Vec<u8>> {
        let driver = self.pool.driver();
        let (address, len) =
            driver.module_global(self.module, &self.scene.symbol("checkpoint_layout"))?;
        if !matches!(len, 8 | 20) {
            return Err("invalid physics checkpoint header".into());
        }
        let mut raw = vec![0u8; len];
        driver.copy_bytes_d2h(&mut raw, address)?;
        Ok(raw)
    }

    fn apply_launch(&mut self, launch: ReverseLaunch) -> Result<()> {
        let driver = self.pool.driver();
        if let Some(width) = launch.span() {
            self.pullback.use_width(self.frames.len(), width)?;
            eprintln!("checkpoint reverse span {width}");
        }
        // Explicit calibration replaces both the grouping and the module's
        // ceiling. A mixed partition reserves memory for joined stages only.
        let limit = if launch.span().is_some() {
            launch.max_blocks_per_sm()
        } else {
            driver
                .optional_global_u32(
                    self.module,
                    &self.scene.symbol("pullback_max_blocks_per_sm"),
                )?
                .unwrap_or(0)
        };
        self.joined_shared_bytes = self.joined_reservation(limit)?;
        if let Some(ns) = self.pullback.estimated_ns {
            eprintln!(
                "checkpoint dynamics estimate {ns} ns for {} worlds, {} ticks, {:?}",
                self.pool.worlds(),
                self.frames.len(),
                self.pullback.spans
            );
        }
        Ok(())
    }

    fn joined_reservation(&self, limit: u32) -> Result<u32> {
        if limit > 32 {
            return Err("invalid reverse residency descriptor".into());
        }
        if limit == 0
            || !self
                .pullback
                .spans
                .iter()
                .any(|s| matches!(s, Span::Joined { .. }))
        {
            return Ok(0);
        }
        let driver = self.pool.driver();
        let kernel = driver.get_function(self.module, &self.scene.symbol("saved_pullback"))?;
        let bytes = driver
            .occupancy_reservation(kernel, 32, limit)?
            .ok_or("requested reverse occupancy is unattainable for this module")?;
        let sms = u64::from(driver.multiprocessor_count()?);
        let blocks = driver.resident_blocks_with_shared(kernel, 32, bytes)?;
        eprintln!(
            "checkpoint reverse max_blocks_per_sm={limit} shared_bytes={bytes} resident_blocks={blocks} sms={sms}"
        );
        Ok(bytes)
    }
}

#[cfg(test)]
mod tests {
    use super::{CHECKPOINT_ABI, Result, ReverseLaunch, Scene, TICK_WORDS, validate_layout};

    #[test]
    fn only_joined_launches_accept_residency_limits() -> Result<()> {
        assert_eq!(ReverseLaunch::new(None, 0)?, ReverseLaunch::default());
        assert!(ReverseLaunch::new(None, 4).is_err());
        assert!(ReverseLaunch::new(Some(0), 4).is_err());
        assert!(ReverseLaunch::new(Some(1), 33).is_err());
        assert_eq!(ReverseLaunch::new(Some(2), 4)?.max_blocks_per_sm(), 4);
        Ok(())
    }

    #[test]
    fn every_cache_width_has_a_unique_checked_stride() -> Result<()> {
        for scene in [Scene::ROBOT, Scene::new(true)] {
            let other = Scene::new(scene.roots() == 1);
            for retained in 0..=super::CONTACTS + 1 {
                let factors = 2 * super::triangle(scene.velocity());
                let active = factors + scene.output() + 1;
                let words = (active + 2 + 2 * super::CONTACTS + 13 * retained).next_multiple_of(4);
                let header = [
                    CHECKPOINT_ABI.to_le_bytes(),
                    (4 * words as u32).to_le_bytes(),
                ];
                let bytes = header.as_flattened();
                let result = super::record_layout(scene, bytes);
                if (1..=super::CONTACTS).contains(&retained) {
                    let layout = result?;
                    assert_eq!(layout.words(), words);
                    assert_eq!(layout.active(), active);
                    assert_eq!(
                        layout.counters(),
                        factors + scene.state() + scene.velocity()
                    );
                    assert!(super::checkpoint_words(other, bytes).is_err());
                    assert!(scene.words_for(retained - 1) < words);
                } else {
                    assert!(result.is_err());
                }
                assert_eq!(
                    validate_layout(scene, bytes).is_ok(),
                    retained == super::CACHED_CONTACTS
                );
            }
        }
        Ok(())
    }

    #[test]
    fn root_blocks_preserve_h_and_identify_each_witness_prefix() -> Result<()> {
        let scene = Scene::new(true);
        for retained in 1..=super::CONTACTS {
            let words = (861 + 630 + 21 + 170 + 3 + 128 + 13 * retained).next_multiple_of(4);
            let header = [6, 4 * words as u32, 35, 6, retained as u32].map(u32::to_le_bytes);
            let bytes = header.as_flattened();
            assert_eq!(super::checkpoint_words(scene, bytes)?, words);
            assert!(super::checkpoint_words(Scene::ROBOT, bytes).is_err());
            assert!(validate_layout(scene, bytes).is_err());
        }
        // 64 retained witnesses with root blocks occupy exactly as much
        // as 48 with a full Q. Neither version nor length is optional.
        let words = scene.words_for(48);
        let header = [6, 4 * words as u32, 35, 6, 64].map(u32::to_le_bytes);
        assert_eq!(
            super::checkpoint_words(scene, header.as_flattened())?,
            words
        );
        assert!(super::checkpoint_words(scene, &header.as_flattened()[..8]).is_err());
        for index in 0..header.len() {
            let mut bad = header;
            bad[index][0] ^= 1;
            assert!(super::checkpoint_words(scene, bad.as_flattened()).is_err());
        }
        Ok(())
    }

    #[test]
    fn equal_strides_keep_their_distinct_solver_predicates() -> Result<()> {
        let scene = Scene::new(true);
        let size = 4 * scene.words_for(48) as u32;
        let whole = [5, size].map(u32::to_le_bytes);
        let split = [6, size, 35, 6, 64].map(u32::to_le_bytes);
        let full = super::record_layout(scene, whole.as_flattened())?;
        let packed = super::record_layout(scene, split.as_flattened())?;
        assert_eq!(full.words(), packed.words());
        let cross = 35 * 6;
        assert_eq!(packed.active() + cross, full.active());
        assert_eq!(packed.counters() + cross, full.counters());
        for layout in [full, packed] {
            assert_eq!(
                layout.counters() + 4 + scene.velocity() + 1,
                layout.active()
            );
        }
        Ok(())
    }

    #[test]
    fn checkpoint_abi_is_exact() -> Result<()> {
        let mut header = [
            CHECKPOINT_ABI.to_le_bytes(),
            (4 * TICK_WORDS as u32).to_le_bytes(),
        ];
        validate_layout(Scene::ROBOT, header.as_flattened())?;
        let carry = Scene::new(true);
        assert!(validate_layout(carry, header.as_flattened()).is_err());
        assert_eq!(carry.tick_words(), 2128);
        // The previous ABI used the same alignment with a different layout.
        header[0] = (CHECKPOINT_ABI - 1).to_le_bytes();
        assert!(validate_layout(Scene::ROBOT, header.as_flattened()).is_err());
        header[0] = CHECKPOINT_ABI.to_le_bytes();
        header[1][0] ^= 4;
        assert!(validate_layout(Scene::ROBOT, header.as_flattened()).is_err());
        Ok(())
    }
}
