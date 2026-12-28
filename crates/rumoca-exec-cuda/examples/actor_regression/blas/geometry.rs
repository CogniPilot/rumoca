// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Packed matrices only. A transpose changes the logical contraction,
//! never the physical row stride or the starting address.

use super::{Matrix, Result, Storage};
use std::ops::Range;

#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub(crate) struct Geometry {
    pub m: u32,
    pub n: u32,
    pub k: u32,
    pub transpose_a: bool,
    pub transpose_b: bool,
    pub alignments: [u32; 3],
    pub(super) bytes: [u64; 3],
}

fn interval(matrix: Matrix) -> Result<Range<u64>> {
    let Matrix {
        data, rows, cols, ..
    } = matrix;
    if data == 0
        || !data.is_multiple_of(matrix.storage.bytes())
        || rows == 0
        || cols == 0
        || rows > i32::MAX as u32
        || cols > i32::MAX as u32
    {
        return Err(
            "expected a nonempty, naturally aligned matrix in the cuBLAS index range".into(),
        );
    }
    let bytes = matrix.storage.bytes() * u64::from(rows) * u64::from(cols);
    let end = data.checked_add(bytes).ok_or("matrix address overflow")?;
    Ok(data..end)
}

// cuBLASLt preferences use 256-byte alignment unless specified otherwise.
// A branch of a minibatch may start at a less aligned address than its allocation.
fn alignment(matrix: Matrix) -> u32 {
    1 << matrix.data.trailing_zeros().min(8)
}

impl Geometry {
    pub(crate) fn check(matrices: [Matrix; 3]) -> Result<Self> {
        Self::check_batch(matrices, 1)
    }
    pub(super) fn check_batch([a, b, c]: [Matrix; 3], count: u32) -> Result<Self> {
        if count == 0 || count > i32::MAX as u32 {
            return Err("invalid batch count".into());
        }
        let span = |x: Matrix| -> Result<Range<u64>> {
            let one = interval(x)?;
            let end = (one.end - one.start)
                .checked_mul(u64::from(count))
                .and_then(|bytes| one.start.checked_add(bytes))
                .ok_or("matrix batch overflow")?;
            Ok(one.start..end)
        };
        let (m, k) = a.shape();
        let (inner, n) = b.shape();
        if a.storage != b.storage
            || (a.storage == Storage::Float && c.storage != Storage::Float)
            || k != inner
            || c.transposed
            || c.shape() != (m, n)
        {
            return Err("incompatible dense product".into());
        }
        let out = span(c)?;
        for span in [span(a)?, span(b)?] {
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
            bytes: [a, b, c].map(|m| m.storage.bytes()),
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
    fn matrix_storage_controls_bounds_and_kernel_identity() -> Result<()> {
        let square = |p| Matrix::new(p, 4, 4);
        let [a, b, c] = [square(256), square(512), square(768)];
        let input = a.stored(Storage::Float);
        let output = c.stored(Storage::Float);
        let narrow = Geometry::check([a, b, c])?;
        let wide = Geometry::check([a, b, output])?;
        assert_ne!(narrow, wide);
        assert_eq!(interval(input)?, 256..320);
        assert!(Geometry::check([input, b, c]).is_err());
        assert!(Geometry::check([input, b.stored(Storage::Float), c]).is_err());
        assert!(interval(square(34).stored(Storage::Float)).is_err());
        // Only the widened destination overlaps the first input.
        assert!(Geometry::check([a, b, square(224)]).is_ok());
        assert!(Geometry::check([a, b, square(224).stored(Storage::Float)]).is_err());
        Ok(())
    }

    #[test]
    fn grouped_spans_include_last_input_and_last_output() -> Result<()> {
        let square = |p| Matrix::new(p, 4, 4);
        let a = square(256);
        let b = square(640);
        let product = |p| [a, b, square(p).stored(Storage::Float)];
        Geometry::check_batch(product(384), 4)?;
        for count in [0, 1 << 31, u32::MAX] {
            assert!(Geometry::check_batch(product(384), count).is_err());
        }
        for p in [380, 388, u64::MAX - 127] {
            Geometry::check(product(p))?;
            assert!(Geometry::check_batch(product(p), 4).is_err());
        }
        let wide = Matrix::new(256, 1 << 30, 1 << 30);
        assert!(Geometry::check_batch([wide; 3], 8).is_err());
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
