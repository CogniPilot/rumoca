//! One-based CSC storage. Coordinates are sorted and unique on entry.

use super::panels;

#[derive(Clone, Debug)]
pub(super) struct Pattern {
    pub starts: Vec<i64>,
    pub rows: Vec<i64>,
    pub order: Vec<i64>,
}

impl Pattern {
    pub(super) fn new(n: usize, coordinates: &[(usize, usize)]) -> Self {
        let mut pattern = Self::in_order(n, coordinates);
        panels::array_reduce_profile(
            (n + 1, coordinates.len()),
            &pattern.starts,
            &pattern.rows,
            pattern.band_height_limit(),
            &mut pattern.order,
        )
        .expect("checked square CSC indices and one vertex per column");
        pattern
    }

    pub(super) fn in_order(n: usize, coordinates: &[(usize, usize)]) -> Self {
        let mut starts = vec![1; n + 1];
        let mut rows = Vec::with_capacity(coordinates.len());
        let mut previous = 0;
        for &(row, column) in coordinates {
            if column != previous {
                starts[previous + 1..=column].fill(rows.len() as i64 + 1);
                previous = column;
            }
            rows.push(row as i64 + 1);
        }
        starts[previous + 1..].fill(rows.len() as i64 + 1);
        Self {
            starts,
            rows,
            order: (1..=n as i64).collect(),
        }
    }

    /// A packed band may use at most a dense matrix or the row and value
    /// buffers of the first sparse capacity doubling, whichever is smaller.
    pub(super) fn band_height_limit(&self) -> i64 {
        let n = self.order.len();
        n.min(self.rows.len().saturating_mul(4) / n) as i64
    }
}
