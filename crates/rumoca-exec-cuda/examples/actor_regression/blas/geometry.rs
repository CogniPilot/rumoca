// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Packed matrices only. A transpose changes the logical contraction,
//! never the physical row stride or the starting address.

use super::{Matrix, Result};
use std::ops::Range;

#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub(crate) struct Geometry {
    pub m: u32,
    pub n: u32,
    pub k: u32,
    pub transpose_a: bool,
    pub transpose_b: bool,
    pub alignments: [u32; 3],
}

fn interval(matrix: Matrix) -> Result<Range<u64>> {
    let Matrix {
        data, rows, cols, ..
    } = matrix;
    if data == 0
        || !data.is_multiple_of(2)
        || rows == 0
        || cols == 0
        || rows > i32::MAX as u32
        || cols > i32::MAX as u32
    {
        return Err("expected a nonempty, BF16-aligned matrix in the cuBLAS index range".into());
    }
    let bytes = 2 * u64::from(rows) * u64::from(cols);
    let end = data.checked_add(bytes).ok_or("matrix address overflow")?;
    Ok(data..end)
}

// cuBLASLt preferences use 256-byte alignment unless specified otherwise.
// A branch of a minibatch may start at a less aligned address than its allocation.
fn alignment(matrix: Matrix) -> u32 {
    1 << matrix.data.trailing_zeros().min(8)
}

impl Geometry {
    pub(crate) fn check([a, b, c]: [Matrix; 3]) -> Result<Self> {
        let (m, k) = a.shape();
        let (inner, n) = b.shape();
        if k != inner || c.transposed || c.shape() != (m, n) {
            return Err("incompatible dense product".into());
        }
        let out = interval(c)?;
        for span in [interval(a)?, interval(b)?] {
            if span.start < out.end && out.start < span.end {
                return Err("dense product overwrites an input".into());
            }
        }
        Ok(Self {
            m,
            n,
            k,
            transpose_a: a.transposed,
            transpose_b: b.transposed,
            alignments: [a, b, c].map(alignment),
        })
    }
}
impl std::fmt::Display for Geometry {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let op = |t| if t { 't' } else { 'n' };
        let [x, y, z] = self.alignments;
        write!(
            f,
            "{}{}-{}-{}-{}-{x}-{y}-{z}",
            op(self.transpose_a),
            op(self.transpose_b),
            self.m,
            self.n,
            self.k
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn transposes_and_offset_submatrices_change_the_schedule_key() -> Result<()> {
        let a = Matrix::new(256, 7, 3).transpose();
        let b = Matrix::new(1028, 7, 11);
        let c = Matrix::new(2048, 3, 11);
        let key = Geometry::check([a, b, c])?;
        assert_eq!(key.to_string(), "tn-3-11-7-256-4-256");
        assert!(Geometry::check([a.transpose(), b, c]).is_err());
        assert!(Geometry::check([a, b, c.transpose()]).is_err());
        Ok(())
    }

    #[test]
    fn rejects_partial_alias_dimension_overflow_and_misalignment() {
        let square = |p| Matrix::new(p, 4, 4);
        let legal = |p| Geometry::check([square(32), square(64), square(p)]).is_ok();
        assert!(legal(96));
        for p in [0, 1, 2, 32, 34, 62, 64, 94, 97, u64::MAX - 1] {
            assert!(!legal(p));
        }
        for m in [0, 1 << 31, u32::MAX] {
            assert!(interval(Matrix::new(256, m, 1)).is_err());
        }
    }
}
