// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Partition an independent lower triangle into horizontal bands.
//!
//! A worker reuses one column operand for multiple rows. Different workers
//! may split that column, but they never own the same pair. Shorter leading
//! principal submatrices can use the very same plan by masking rows.
//!
//! Adapted from the column sharing in hess_columns, NablaEngine
//! (Copyright 2026 The NablaEngine Authors, Apache-2.0).
//! <https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/g1_engine/step.py>
//! Here a shortest path over row boundaries also chooses the tile height.

/// Each lane of a band visits `first..end` at the given stride.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Column {
    pub column: u32,
    pub first: u32,
    pub stride: u32,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Band {
    pub begin: u32,
    pub end: u32,
    /// Maximum number of rows assigned to one worker.
    pub rows: u32,
    pub active: u32,
}

impl Band {
    fn new(begin: u32, end: u32, rows: u32) -> Self {
        let active = (0..end)
            .map(|column| (end - column.max(begin)).div_ceil(rows))
            .sum();
        Self {
            begin,
            end,
            rows,
            active,
        }
    }

    /// Interleave the rows of a column across its workers. Each row has
    /// exactly one residue modulo the stride for its column.
    pub fn columns(&self) -> impl Iterator<Item = Column> + '_ {
        (0..self.end).flat_map(move |column| {
            let first = column.max(self.begin);
            let stride = (self.end - first).div_ceil(self.rows);
            (0..stride).map(move |offset| Column {
                column,
                first: first + offset,
                stride,
            })
        })
    }
}

/// Minimize visits to the bands, then the total number of row slots.
/// Summed row counts cannot exceed the side, so one fewer band always wins.
/// Code generation and schedule estimation must use the same partition.
pub fn fewest_bands(side: u32, workers: u32, max_rows: u32) -> Option<Vec<Band>> {
    schedule(side, workers, max_rows, |band| {
        Some(u64::from(side) + 1 + u64::from(band.rows))
    })
}

/// Minimum additive cost partition for a team that can cover a full row.
/// The caller can charge only executions that reach a given band, using
/// the support distribution of the workload. Equal costs favor fewer
/// barriers, then larger leading bands. Bound the search to small teams.
pub fn schedule(
    side: u32,
    workers: u32,
    max_rows: u32,
    mut cost: impl FnMut(Band) -> Option<u64>,
) -> Option<Vec<Band>> {
    if side == 0 || side > workers || workers > 256 || max_rows == 0 {
        return None;
    }
    let mut suffix = vec![None; side as usize + 1];
    suffix[side as usize] = Some((0u64, 0u32, None));
    for begin in (0..side).rev() {
        let mut best = None;
        let choices = (1..=max_rows.min(side - begin))
            .flat_map(|rows| (begin + rows..=side).rev().map(move |end| (end, rows)));
        for (end, rows) in choices {
            let band = Band::new(begin, end, rows);
            if band.active > workers {
                continue;
            }
            let Some((rest, count, _)) = suffix[end as usize] else {
                continue;
            };
            let Some(total) = cost(band).and_then(|c| c.checked_add(rest)) else {
                continue;
            };
            let key = (total, count + 1, std::cmp::Reverse(end), rows);
            if best.is_none_or(|(old, _)| key < old) {
                best = Some((key, band));
            }
        }
        suffix[begin as usize] = best.map(|((total, count, ..), band)| (total, count, Some(band)));
    }
    let mut result = Vec::new();
    let mut start = 0;
    while start < side {
        let (_, _, Some(band)) = suffix[start as usize]? else {
            return None;
        };
        result.push(band);
        start = band.end;
    }
    Some(result)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_cell_has_one_writer_for_every_leading_submatrix() {
        for side in 1..=32 {
            for cap in 1..=8 {
                check_partition(side, cap);
            }
        }
    }

    fn check_partition(side: u32, cap: u32) {
        let bands = fewest_bands(side, 32, cap).unwrap();
        let mut visits = [[0u8; 32]; 32];
        for band in bands {
            assert!(band.active <= 32 && band.rows <= cap);
            assert_eq!(band.columns().count(), band.active as usize);
            visit_band(&mut visits, band);
        }
        for (i, row) in visits.iter().enumerate() {
            for (j, &count) in row.iter().enumerate() {
                assert_eq!(count, u8::from(j <= i && i < side as usize));
            }
        }
    }

    fn visit_band(visits: &mut [[u8; 32]; 32], band: Band) {
        for c in band.columns() {
            let rows = (c.first..band.end).step_by(c.stride as usize);
            assert!(rows.clone().count() <= band.rows as usize);
            for i in rows {
                visits[i as usize][c.column as usize] += 1;
            }
        }
    }

    #[test]
    fn placement_depends_on_cost_and_respects_infeasibility() {
        let plan = schedule(12, 32, 4, |band| Some(u64::from(band.rows) + 50)).unwrap();
        assert_eq!(plan, [Band::new(0, 12, 3)]);
        let plan = schedule(12, 32, 4, |band| (band.rows <= 2).then_some(1)).unwrap();
        assert!(plan.len() > 1);
        assert!(schedule(3, 3, 1, |_| Some(u64::MAX)).is_none());
        assert!(schedule(12, 3, 1, |_| Some(1)).is_none());
        assert!(schedule(0, 32, 4, |_| Some(1)).is_none());
        assert!(schedule(9, 32, 2, |_| None).is_none());
    }
}
