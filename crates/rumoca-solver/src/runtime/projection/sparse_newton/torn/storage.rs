//! One-based views of a checked affine layout for Rumoca.LinearAlgebra.Sparse.Affine.

use std::ops::Range;

use rumoca_ir_solve::AffineEliminationLayout;

/// The column-major range tables contain one-based inclusive bounds.
fn slots([first, last]: [i64; 2]) -> Range<usize> {
    first as usize - 1..last as usize
}

/// Row indices address the same slots as the block's compact Jacobian.
#[derive(Clone)]
pub(super) struct Pattern {
    /// First and last slot, then the certified pivot slot. A residual
    /// equation has no causal pivot and stores zero in that position.
    pub(super) ranges: Vec<[i64; 3]>,
    pub(super) index: Vec<i64>,
}

impl Pattern {
    pub(super) fn new(layout: &AffineEliminationLayout) -> Self {
        let n = layout.pattern().rows() as usize;
        let mut ranges = Vec::with_capacity(n);
        let mut index = Vec::new();
        for row in 0..n {
            let first = index.len() as i64 + 1;
            index.extend(layout.row_columns(row).iter().map(|&j| j as i64 + 1));
            ranges.push([first, index.len() as i64, 0]);
        }
        for &(row, target) in layout.causal() {
            let slot = layout
                .row_columns(row)
                .binary_search(&target)
                .expect("the causal diagonal belongs to the certified row");
            ranges[row][2] = ranges[row][0] + slot as i64;
        }
        Self { ranges, index }
    }

    pub(super) fn row(&self, row: usize) -> Range<usize> {
        let [first, last, _] = self.ranges[row];
        slots([first, last])
    }

    /// The pivot test receives only the slice of this row.
    pub(super) fn diagonal(&self, row: usize) -> Option<i64> {
        let [first, _, selected] = self.ranges[row];
        (selected != 0).then(|| selected - first + 1)
    }

    /// Exclude identical prefixes and suffixes of a compact source. The
    /// one-based last column of each range is its exclusive Rust endpoint.
    pub(super) fn changed_rows(&self, held: &[f64], next: &[f64]) -> Range<usize> {
        debug_assert_eq!(held.len(), self.index.len());
        debug_assert_eq!(next.len(), self.index.len());
        let mut entries = held.iter().zip(next).enumerate();
        let differs = |&(_, (a, b)): &(usize, (&f64, &f64))| a.to_bits() != b.to_bits();
        let Some((first, _)) = entries.find(differs) else {
            return 0..0;
        };
        let last = entries.rfind(differs).map_or(first, |(slot, _)| slot);
        let row = |slot| {
            self.ranges
                .partition_point(|range| range[1] as usize <= slot)
        };
        row(first)..row(last) + 1
    }
}

/// Each column is a source row and its coordinate. Guard promotions precede
/// numerical promotions, whose ordering follows the elimination itself.
#[derive(Clone, Default)]
pub(super) struct Partition {
    pub(super) causal: Vec<[i64; 2]>,
    pub(super) tears: Vec<[i64; 2]>,
}

impl Partition {
    pub(super) fn reset(&mut self, layout: &AffineEliminationLayout) {
        self.causal.clear();
        self.tears.clear();
        for (&row, &column) in layout.residuals().iter().zip(layout.tears()) {
            self.promote(row, column);
        }
    }

    pub(super) fn promote(&mut self, row: usize, column: usize) {
        self.tears.push([row as i64 + 1, column as i64 + 1]);
    }

    pub(super) fn retain(&mut self, row: usize, target: usize) {
        self.causal.push([row as i64 + 1, target as i64 + 1]);
    }

    pub(super) fn reduced_size(&self) -> usize {
        self.tears.len()
    }

    pub(super) fn shape(&self, slots: usize) -> (usize, usize, usize) {
        (self.causal.len(), self.reduced_size(), slots)
    }
}

/// Each coordinate owns a contiguous range of sorted tear columns. Ranges
/// are appended in elimination order. A future dependency has an empty
/// range until its step is recovered or promoted.
#[derive(Clone)]
pub(super) struct Recovery {
    pub(super) bounds: Vec<[i64; 2]>,
    pub(super) columns: Vec<i64>,
    pub(super) weights: Vec<f64>,
    /// A target occurs once per elimination, so it identifies a support union.
    seen: Vec<usize>,
    buffer: Vec<f64>,
}

impl Recovery {
    pub(super) fn new(n: usize, capacity: usize) -> Self {
        Self {
            bounds: vec![[1, 0]; n],
            columns: Vec::new(),
            weights: Vec::new(),
            seen: vec![usize::MAX; capacity],
            buffer: vec![0.0; capacity],
        }
    }

    pub(super) fn clear(&mut self) {
        self.bounds.fill([1, 0]);
        self.seen.fill(usize::MAX);
        self.columns.clear();
        self.weights.clear();
    }

    fn close(&mut self, target: usize, first: usize) {
        self.bounds[target] = [first as i64 + 1, self.columns.len() as i64];
    }

    pub(super) fn unit(&mut self, target: usize, column: usize) {
        let first = self.columns.len();
        self.columns.push(column as i64 + 1);
        self.weights.push(1.0);
        self.close(target, first);
    }

    pub(super) fn union(&mut self, target: usize, dependencies: &[usize]) {
        let first = self.columns.len();
        for &other in dependencies {
            self.include(target, other);
        }
        self.columns[first..].sort_unstable();
        self.weights.resize(self.columns.len(), 0.0);
        self.close(target, first);
    }

    fn include(&mut self, target: usize, dependency: usize) {
        for slot in slots(self.bounds[dependency]) {
            let column = self.columns[slot];
            let previous = &mut self.seen[column as usize - 1];
            if *previous != target {
                *previous = target;
                self.columns.push(column);
            }
        }
    }

    /// A failed update invalidates the whole elimination. A successful one
    /// reports whether consumers may have to recompute their own responses.
    pub(super) fn update(
        &mut self,
        partition: &Partition,
        target: usize,
        pivot: f64,
        index: &[i64],
        values: &[f64],
    ) -> Option<bool> {
        let shape = (
            index.len(),
            self.bounds.len(),
            self.columns.len(),
            partition.reduced_size(),
        );
        let (valid, changed) = super::affine::array_response(
            shape,
            target as i64 + 1,
            pivot,
            index,
            values,
            self.bounds.as_flattened(),
            &self.columns,
            &mut self.weights,
            partition.tears.as_flattened(),
            &mut self.buffer[..partition.reduced_size()],
        )?;
        valid.then_some(changed)
    }
}
