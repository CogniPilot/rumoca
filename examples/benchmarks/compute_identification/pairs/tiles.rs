// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Collapse identical emitted bands before asking the estimator for a cost.
//! A row limit is a search bound, not an instruction count.

use super::{Result, data::Plan};
use rumoca_phase_schedule::triangle;
use std::{fs, path::Path};

const CHOICES: usize = 9;

pub(super) fn read_side(path: &Path) -> Result<Option<u32>> {
    let path = path.join("triangle.tsv");
    if !path.try_exists()? {
        return Ok(None);
    }
    let side = fs::read_to_string(path)?.trim().parse::<u32>()?;
    if side == 0 {
        return Err("empty triangle profile".into());
    }
    Ok(Some(side))
}

pub(super) struct Tiles {
    visits: [u32; CHOICES],
    representative: [u32; CHOICES],
}

impl Tiles {
    pub(super) fn new(side: Option<u32>, width: u32, anchor: u32) -> Result<Self> {
        let mut tiles = Self {
            visits: [0; CHOICES],
            representative: std::array::from_fn(|i| i as u32),
        };
        let Some(side) = side else {
            // Retain all choices when replaying profiles without an extent.
            return Ok(tiles);
        };
        let mut partitions = vec![Vec::new()];
        for limit in 1..CHOICES {
            let bands = triangle::fewest_bands(side, width, limit as u32)
                .ok_or("unsupported triangle extent")?;
            tiles.visits[limit] = u32::try_from(bands.len())?;
            partitions.push(bands);
        }
        // Compare full plans. Equal visit counts alone say nothing about
        // row ownership or about the order of the generated lane jobs.
        for (i, partition) in partitions.iter().enumerate().skip(1) {
            let first = partitions.iter().position(|p| p == partition).unwrap();
            tiles.representative[i] = if partitions.get(anchor as usize) == Some(partition) {
                anchor
            } else {
                first as u32
            };
        }
        Ok(tiles)
    }

    pub(super) fn counts(&self, limit: u32) -> Result<[f64; 2]> {
        if self.visits[1] == 0 {
            // The producer encodes its queue depth in this field.
            return Ok([0.; 2]);
        }
        let visits = self
            .visits
            .get(limit as usize)
            .ok_or("invalid triangle limit")?;
        Ok([*visits, self.visits[1]].map(f64::from))
    }

    pub(super) fn choices(&self) -> Vec<u32> {
        (0..CHOICES as u32)
            .filter(|&i| self.representative[i as usize] == i)
            .collect()
    }

    // Trial plans are checked by decode_plan. Zero is the untiled path.
    pub(super) fn canonical(&self, mut plan: Plan) -> Plan {
        plan[7] = self.representative[plan[7] as usize];
        plan
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_merge_equal_partitions_and_keep_the_anchor() {
        let tiles = Tiles::new(Some(16), 32, 5).unwrap();
        assert_eq!(tiles.choices(), [0, 1, 2, 3, 5, 6]);
        assert_eq!(tiles.counts(0).unwrap(), [0., 5.]);
        assert_eq!(tiles.counts(1).unwrap(), [5., 5.]);
        assert_eq!(tiles.counts(3).unwrap(), [2., 5.]);
        assert_eq!(tiles.counts(5).unwrap(), [2., 5.]);
        assert_eq!(tiles.counts(8).unwrap(), [1., 5.]);
        assert!(tiles.counts(9).is_err());
        let mut p = Plan::default();
        p[7] = 4;
        assert_eq!(tiles.canonical(p)[7], 5);
    }

    #[test]
    fn folding_preserves_every_lane_job_for_each_admitted_size() {
        for side in 1..=32 {
            let tiles = Tiles::new(Some(side), 32, 4).unwrap();
            let partitions: Vec<_> = (1..CHOICES as u32)
                .map(|n| triangle::fewest_bands(side, 32, n).unwrap())
                .collect();
            for (i, partition) in partitions.iter().enumerate() {
                let representative = tiles.representative[i + 1] as usize;
                assert_eq!(partition, &partitions[representative - 1]);
                assert_eq!(tiles.representative[representative], representative as u32);
            }
        }
    }

    #[test]
    fn capture_without_side_retains_all_choices() {
        let tiles = Tiles::new(None, 32, 3).unwrap();
        assert_eq!(tiles.choices().len(), CHOICES);
        assert_eq!(tiles.counts(5).unwrap(), [0.; 2]);
        assert_eq!(tiles.counts(32).unwrap(), [0.; 2]);
        assert!(Tiles::new(Some(33), 32, 3).is_err());
    }
}
