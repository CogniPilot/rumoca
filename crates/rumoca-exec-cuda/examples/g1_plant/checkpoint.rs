// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A recorded interval owns independent primal inputs and outputs. The
//! backward sweep shares temporary cotangents between serial decisions.

use super::{Interval, Observation, Ptr, Result, Scene, Span};

const CHECKPOINT_ABI: u32 = 5;
const CONTACTS: usize = 64;
const CACHED_CONTACTS: usize = 8;
pub(crate) const TICK_WORDS: usize = Scene::ROBOT.tick_words();

impl Scene {
    // Two factors, step output, dt, limit count and mask, and the contact
    // tickets, coefficients and cached geometry. SavedStep is 16-byte aligned.
    pub(crate) const fn tick_words(self) -> usize {
        self.words_for(CACHED_CONTACTS)
    }

    const fn words_for(self, retained: usize) -> usize {
        let factors = self.velocity() * (self.velocity() + 1);
        (factors + self.output() + 3 + 2 * CONTACTS + 13 * retained).next_multiple_of(4)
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

/// Own one interval of recorded physics, including the graph's indirection slot.
pub(crate) fn checkpoint(physics: &mut Interval<'_>) -> Result<(Checkpoint, Ptr, usize)> {
    let words = physics.bind_variable_checkpoint(ReverseLaunch::default())?;
    let ticks = physics.frames.len();
    let bytes = ticks.checked_mul(4 * words).ok_or("record overflow")?;
    let base = physics.pool.rows(bytes)?;
    let slot = physics.pool.bytes(size_of_val(&base))?;
    physics
        .pool
        .driver()
        .copy_bytes_h2d(slot, &base.to_le_bytes())?;
    Ok((
        Checkpoint {
            slot,
            input: physics.frames[0].x,
            output: physics.frames[ticks - 1].z,
            observation: None,
            status: physics.status,
        },
        base,
        words,
    ))
}

fn checkpoint_words(scene: Scene, bytes: &[u8]) -> Result<usize> {
    for retained in [CACHED_CONTACTS, CONTACTS] {
        let words = scene.words_for(retained);
        let expected = [
            CHECKPOINT_ABI.to_le_bytes(),
            (4 * words as u32).to_le_bytes(),
        ];
        if bytes == expected.as_flattened() {
            return Ok(words);
        }
    }
    Err("incompatible physics checkpoint ABI".into())
}

fn validate_layout(scene: Scene, bytes: &[u8]) -> Result<()> {
    if checkpoint_words(scene, bytes)? != scene.tick_words() {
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
        let header = self.header()?;
        validate_layout(self.scene, &header)?;
        self.apply_launch(launch)
    }

    pub(crate) fn bind_variable_checkpoint(&mut self, launch: ReverseLaunch) -> Result<usize> {
        let words = checkpoint_words(self.scene, &self.header()?)?;
        self.apply_launch(launch)?;
        Ok(words)
    }

    fn header(&self) -> Result<[u8; 8]> {
        let driver = self.pool.driver();
        let (address, len) =
            driver.module_global(self.module, &self.scene.symbol("checkpoint_layout"))?;
        let mut raw = [0u8; 8];
        if len != raw.len() {
            return Err("invalid physics checkpoint header".into());
        }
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
    fn full_witnesses_require_variable_width_storage() -> Result<()> {
        for scene in [Scene::ROBOT, Scene::new(true)] {
            let words = scene.words_for(super::CONTACTS);
            let header = [
                CHECKPOINT_ABI.to_le_bytes(),
                (4 * words as u32).to_le_bytes(),
            ];
            assert_eq!(
                super::checkpoint_words(scene, header.as_flattened())?,
                words
            );
            assert!(validate_layout(scene, header.as_flattened()).is_err());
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
