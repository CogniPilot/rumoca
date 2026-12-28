// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Check compact producer packet sizes against the measured ABI. Only
//! the complete support groups have an aligned, padded consumer contract.

use super::{Result, stage_traffic};

pub(super) struct Traffic {
    widths: Vec<u32>,
    savings: [f64; 5],
}

impl Traffic {
    pub(super) fn new(side: Option<u32>, lanes: u32, sector_bytes: u32) -> Result<Self> {
        let mut model = Self {
            widths: vec![1],
            savings: [0.; 5],
        };
        // Older captures do not establish the producer's output pitch.
        let Some(columns) = side.filter(|n| *n > 0 && n.is_multiple_of(4)) else {
            return Ok(model);
        };
        // Successive lanes own three contiguous Jacobian axes each.
        let scalar = std::mem::size_of::<f32>() as u32;
        let stride = columns
            .checked_mul(3 * scalar)
            .ok_or("invalid Jacobian pitch")?;
        for width in [2, 4] {
            let (traffic, savings) = stage_traffic::apply(
                lanes.into(),
                (width * scalar).into(),
                stride.into(),
                0.,
                sector_bytes.into(),
                scalar.into(),
            )
            .map_err(|e| format!("invalid store layout {e:?}"))?;
            if traffic[0] > 0. && (0.0..=1.0).contains(&savings) {
                model.widths.push(width);
                model.savings[width as usize] = savings;
            }
        }
        Ok(model)
    }

    pub(super) fn choices(&self) -> &[u32] {
        &self.widths
    }

    pub(super) fn savings(&self, width: u32) -> Result<f64> {
        if !self.widths.contains(&width) {
            return Err("producer store width incompatible with recorded layout".into());
        }
        Ok(self.savings[width as usize])
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::BTreeSet;

    #[test]
    fn width_needs_both_a_verified_pitch_and_a_compatible_sector() {
        for side in [None, Some(0), Some(6), Some(11)] {
            let model = Traffic::new(side, 32, 32).unwrap();
            assert_eq!(model.choices(), [1]);
            assert!(model.savings(4).is_err());
        }
        let pairs = Traffic::new(Some(8), 32, 8).unwrap();
        assert_eq!(pairs.choices(), [1, 2]);
        let full = Traffic::new(Some(16), 32, 32).unwrap();
        assert_eq!(full.choices(), [1, 2, 4]);
        assert_eq!(full.savings(1).unwrap(), 0.);
        assert_eq!(full.savings(2).unwrap(), 0.5);
        assert_eq!(full.savings(4).unwrap(), 0.75);
        assert!(full.savings(3).is_err());
    }

    fn access(lanes: u32, stride: u32, bytes: u32, size: u32, offset: u32) -> [f64; 3] {
        stage_traffic::apply(
            lanes.into(),
            bytes.into(),
            stride.into(),
            offset.into(),
            size.into(),
            4.,
        )
        .unwrap()
        .0
    }

    #[test]
    fn aligned_sector_model_matches_enumeration_including_partial_warps() {
        for size in [16_u32, 32, 64, 128] {
            for bytes in [4, 8, 16] {
                for stride in [bytes, 2 * bytes, 3 * bytes, size, 3 * size] {
                    for offset in (0..size * 2).step_by(bytes as usize) {
                        let mut unique = BTreeSet::new();
                        for n in 0..=32 {
                            let actual = unique.len() as u32;
                            let ideal = (n * bytes).div_ceil(size);
                            assert_eq!(
                                access(n, stride, bytes, size, offset),
                                [actual, ideal, actual - ideal].map(f64::from)
                            );
                            unique.insert((n * stride + offset) / size);
                        }
                    }
                }
            }
        }
    }

    #[test]
    fn reject_unaligned_strides_offsets_and_partial_sectors() {
        for scalar in [0., -1., 1.5, 3., 16.] {
            let (_, savings) = stage_traffic::apply(32., 8., 192., 0., 32., scalar).unwrap();
            assert_eq!(savings, -1.);
        }
        for (stride, width, size, offset) in [
            (8, 0, 32, 0),
            (4, 8, 32, 0),
            (12, 8, 32, 0),
            (16, 16, 32, 4),
            (16, 16, 24, 0),
        ] {
            assert_eq!(access(32, stride, width, size, offset), [-1.; 3]);
        }
    }

    #[test]
    fn packets_leave_the_ideal_count_unchanged_when_rows_are_sector_separated() {
        for (bytes, requested, excess) in [(4, 512., 448.), (8, 256., 192.), (16, 128., 64.)] {
            let counts = access(32, 192, bytes, 32, 0);
            let totals = counts.map(|v| v * (64 / bytes) as f64);
            assert_eq!(totals, [requested, 64., excess]);
        }
    }
}
