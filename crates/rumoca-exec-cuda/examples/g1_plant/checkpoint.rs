// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A recorded interval owns independent primal inputs and outputs. The
//! backward sweep shares temporary cotangents between serial decisions.

use super::{Interval, NV, OUTPUT, Observation, Ptr, Result, Span};

const CHECKPOINT_ABI: u32 = 5;
const CONTACTS: usize = 64;
const CACHED_CONTACTS: usize = 8;
const TRIANGLE: usize = NV * (NV + 1) / 2;
// Two factors, step output, dt, limit count and mask, and the contact
// tickets, coefficients and cached geometry. SavedStep is 16-byte aligned.
pub(crate) const TICK_WORDS: usize =
    (2 * TRIANGLE + OUTPUT + 3 + 2 * CONTACTS + 13 * CACHED_CONTACTS).next_multiple_of(4);

// The device resolves the saved physics data through a pointer slot. A
// resident graph can populate it once, an external caller can rebind it.
#[derive(Clone, Copy)]
pub(crate) struct Checkpoint {
    pub(crate) slot: Ptr,
    pub(crate) input: Ptr,
    pub(crate) output: Ptr,
    pub(crate) observation: Observation,
    pub(crate) status: Ptr,
}

fn validate_layout(bytes: &[u8]) -> Result<()> {
    let expected = [
        CHECKPOINT_ABI.to_le_bytes(),
        (4 * TICK_WORDS as u32).to_le_bytes(),
    ];
    if bytes != expected.as_flattened() {
        return Err("incompatible physics checkpoint ABI".into());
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
        let driver = self.pool.driver();
        let (address, len) = driver.module_global(self.module, "G1Split_checkpoint_layout")?;
        let mut raw = [0u8; 8];
        if len != raw.len() {
            return Err("invalid physics checkpoint header".into());
        }
        driver.copy_bytes_d2h(&mut raw, address)?;
        validate_layout(&raw)?;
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
                .optional_global_u32(self.module, "G1Split_pullback_max_blocks_per_sm")?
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
        let kernel = driver.get_function(self.module, "G1Split_saved_pullback")?;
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
    use super::{CHECKPOINT_ABI, Result, ReverseLaunch, TICK_WORDS, validate_layout};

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
    fn checkpoint_abi_is_exact() -> Result<()> {
        let mut header = [
            CHECKPOINT_ABI.to_le_bytes(),
            (4 * TICK_WORDS as u32).to_le_bytes(),
        ];
        validate_layout(header.as_flattened())?;
        // The previous ABI used the same alignment with a different layout.
        header[0] = (CHECKPOINT_ABI - 1).to_le_bytes();
        assert!(validate_layout(header.as_flattened()).is_err());
        header[0] = CHECKPOINT_ABI.to_le_bytes();
        header[1][0] ^= 4;
        assert!(validate_layout(header.as_flattened()).is_err());
        Ok(())
    }
}
