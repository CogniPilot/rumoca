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
        let mut order = vec![0; n];
        panels::array_reduce_profile((starts.len(), rows.len()), &starts, &rows, &mut order)
            .expect("checked square CSC indices and one vertex per column");
        Self {
            starts,
            rows,
            order,
        }
    }
}
