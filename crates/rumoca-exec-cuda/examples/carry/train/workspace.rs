// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Checkpoints are live from the forward sweep to the last physics pullback.
//! The same stream then runs target construction, actor fit and critic fit in
//! order. Their transient allocations can occupy the expired checkpoint range.
use super::{H, Pool, Ptr, Result};

pub(super) struct Checkpoints {
    pub base: Ptr,
    pub stride: u32,
}

impl Checkpoints {
    pub(super) fn new(pool: &mut Pool<'_>, words: usize, ticks: usize) -> Result<Self> {
        let stride = [ticks, words, size_of::<f32>()]
            .into_iter()
            .try_fold(pool.worlds(), usize::checked_mul)
            .and_then(|bytes| u32::try_from(bytes).ok())
            .filter(|&bytes| bytes > 0)
            .ok_or("invalid checkpoint stride")?;
        let len = (stride as usize)
            .checked_mul(H as usize)
            .ok_or("checkpoint size overflow")?;
        Ok(Self {
            base: pool.bytes(len)?,
            stride,
        })
    }

    pub(super) fn after_reverse(&self) -> Result<Scratch> {
        let end = self
            .base
            .checked_add(u64::from(self.stride) * u64::from(H))
            .ok_or("checkpoint range overflow")?;
        Ok(Scratch {
            cursor: self.base,
            end,
        })
    }
}

pub(super) struct Scratch {
    cursor: Ptr,
    end: Ptr,
}

impl Scratch {
    fn take(&mut self, bytes: usize) -> Option<Ptr> {
        // Match the input alignment used by the cuBLAS geometry checks.
        let base = self.cursor.checked_next_multiple_of(256)?;
        let next = base.checked_add(u64::try_from(bytes).ok()?)?;
        if next > self.end || bytes == 0 {
            return None;
        }
        self.cursor = next;
        Some(base)
    }

    pub(super) fn bytes(&mut self, pool: &mut Pool<'_>, bytes: usize) -> Result<Ptr> {
        // At small world counts the optimizer minibatch may exceed the tape.
        self.take(bytes).map_or_else(|| pool.bytes(bytes), Ok)
    }

    /// Target arrays remain live for both regressions. Each regression consumes
    /// a private sequence of temporaries starting after the last such array.
    pub(super) fn regression(&self) -> Self {
        Self { ..*self }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn regression_reuses_only_the_tail_after_live_targets() -> Result<()> {
        let checkpoint = Checkpoints {
            base: 256,
            stride: 64,
        };
        let mut scratch = checkpoint.after_reverse()?;
        assert_eq!(scratch.take(257), Some(256));
        let mut actor = scratch.regression();
        let mut critic = scratch.regression();
        assert_eq!(actor.take(1024), Some(768));
        assert_eq!(critic.take(256), Some(768));
        assert_eq!(critic.take(512), Some(1024));
        assert_eq!(actor.take(256), Some(1792));
        assert!(critic.take(4096).is_none());
        Ok(())
    }

    #[test]
    fn fit_slices_are_aligned_and_never_cross_the_tape_boundary() {
        let mut range = Scratch {
            cursor: 513,
            end: 1280,
        };
        assert_eq!(range.take(1), Some(768));
        assert_eq!(range.take(257), None);
        assert_eq!(range.take(usize::MAX), None);
        assert_eq!(range.take(256), Some(1024));
        assert_eq!(range.take(1), None);
        let mut end = Scratch {
            cursor: Ptr::MAX - 8,
            end: Ptr::MAX,
        };
        assert_eq!(end.take(1), None);
    }
}
