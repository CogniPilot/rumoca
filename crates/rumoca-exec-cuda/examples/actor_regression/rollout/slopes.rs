// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A fixed policy only needs activation derivatives for the observation VJP.
//! Step zero uses the scratch tape so the layer audit can still read its
//! reconstructed inputs. All other saved steps have distinct storage.

use super::{Dense, Ptr, Result};

pub(super) struct Tape {
    slots: usize,
    bytes: u64,
    base: Ptr,
    offsets: Vec<Option<u64>>,
}

impl Dense {
    /// If recomputation reads a different operand, all downstream values
    /// depending on that operand must also be rebuilt for the pullback.
    pub(crate) fn replay_changes_inputs(&self) -> bool {
        self.layers
            .iter()
            .any(|l| l.precision.original_weights(true))
    }

    fn slope_layout(&self) -> Result<(u64, Vec<Option<u64>>)> {
        let mut bytes = 0_u64;
        let mut offsets = Vec::with_capacity(self.layers.len());
        for (l, shape) in self.layers.iter().zip(&self.network.layers) {
            if l.slope == 0 {
                offsets.push(None);
            } else {
                offsets.push(Some(bytes));
                bytes = bytes
                    .checked_add(4 * u64::from(self.rows) * u64::from(shape.outputs))
                    .ok_or("activation tape size overflow")?;
            }
        }
        Ok((bytes, offsets))
    }

    /// Report the layout used by allocation. Reconstructed weights with
    /// different precision make the rollout derivatives unusable.
    pub(crate) fn slope_record_bytes(&self) -> Result<usize> {
        if self.replay_changes_inputs() {
            return Ok(0);
        }
        Ok(usize::try_from(self.slope_layout()?.0)?)
    }

    pub(crate) fn retain_slopes(
        &mut self,
        horizon: usize,
        budget: u64,
        mut alloc: impl FnMut(usize) -> Result<Ptr>,
    ) -> Result<()> {
        if self.replay_changes_inputs() || budget == 0 {
            return Ok(());
        }
        let (bytes, offsets) = self.slope_layout()?;
        let slots = capacity(horizon, budget, bytes);
        let size = usize::try_from(bytes * slots as u64)?;
        eprintln!("policy slope storage decisions={slots}/{horizon} bytes={size} budget={budget}");
        if slots > 0 {
            self.saved = Some(Tape {
                slots,
                bytes,
                offsets,
                base: alloc(size)?,
            });
        }
        Ok(())
    }

    pub(crate) fn retained(&self, step: usize) -> bool {
        self.saved
            .as_ref()
            .is_some_and(|s| (1..=s.slots).contains(&step))
    }

    pub(super) fn slope(&self, layer: usize, step: usize) -> Ptr {
        if let Some(tape) = &self.saved
            && self.retained(step)
            && let Some(offset) = tape.offsets[layer]
        {
            return tape.base + (step as u64 - 1) * tape.bytes + offset;
        }
        self.layers[layer].slope
    }
}

fn capacity(horizon: usize, budget: u64, bytes: u64) -> usize {
    let fit = budget.checked_div(bytes).unwrap_or(0);
    fit.min(horizon.saturating_sub(1) as u64) as usize
}

#[cfg(test)]
mod tests {
    use super::*;
    fn network(rows: u32) -> Result<Dense> {
        use super::super::{Network, schedule::Schedule};
        let mut ptr = 4096;
        Dense::new(
            Network::new(&[3, 4, 2], &[7, 8, 4, 3])?,
            rows,
            16,
            &Schedule::parse("split_k=[]")?,
            |bytes| {
                let base = ptr;
                ptr += bytes.next_multiple_of(16) as u64;
                Ok(base)
            },
        )
    }

    #[test]
    fn decoder_slots_are_disjoint_and_skip_unrelated_derivatives() -> Result<()> {
        let mut net = network(8)?;
        let frame = 8 * 4 * (8 + 4);
        assert_eq!(net.slope_record_bytes()?, frame as usize);
        let base = 1 << 24;
        net.retain_slopes(8, 2 * frame + 1, |bytes| {
            assert_eq!(bytes as u64, 2 * frame);
            Ok(base)
        })?;
        let d = net.network.decoder;
        assert!(!net.retained(0));
        assert!(net.retained(1));
        assert!(net.retained(2));
        assert!(!net.retained(3));
        assert_eq!(net.slope(d, 3), net.slope(d, 0));
        assert_eq!(net.slope(0, 1), 0);
        assert_eq!(net.slope(d, 1), base);
        assert_eq!(net.slope(d + 1, 1), base + 8 * 4 * 8);
        assert_eq!(net.slope(d, 2), base + frame);
        assert_eq!(net.slope(d + 2, 2), 0);
        Ok(())
    }

    #[test]
    fn preserve_the_distinct_vector_rematerialization() -> Result<()> {
        let mut net = network(1)?;
        assert!(net.replay_changes_inputs());
        assert!(!network(2)?.replay_changes_inputs());
        assert_eq!(net.slope_record_bytes()?, 0);
        net.retain_slopes(64, u64::MAX, |_| Err("unexpected allocation".into()))?;
        assert!(!net.retained(1));
        Ok(())
    }

    #[test]
    fn only_whole_frames_fit_after_scratch() {
        assert_eq!(capacity(3, 19, 10), 1);
        assert_eq!(capacity(3, 20, 10), 2);
        assert_eq!(capacity(3, u64::MAX, 10), 2);
        assert_eq!(capacity(3, 20, 0), 0);
        assert_eq!(capacity(0, 20, 10), 0);
    }
}
