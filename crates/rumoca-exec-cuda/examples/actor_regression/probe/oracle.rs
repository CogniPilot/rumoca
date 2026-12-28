// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A cancellation check for FP32 partial sums. Write A(i,t) = x(i) z(t)
//! and B(t,j) = z(t) y(j) s(t), all signs. The leading half plus one
//! of s is positive. Every sum, including all partial sums in any order,
//! fits exactly in FP32. A BF16 partial can lose the residual of 1 or 2.

use super::{Matrix, Result};

const X: u32 = 37;
const Y: u32 = 257;
const Z: u32 = 103;

fn sign(index: u32, axis: u32) -> u16 {
    let value = index.wrapping_mul(0x9e37_79b9).rotate_left(axis % 31);
    ((value >> 16) as u16) & 0x8000
}

fn signs(row: u32, column: u32, left: bool, k: u32) -> u16 {
    if left {
        sign(row, X) ^ sign(column, Z)
    } else {
        let negate = if row < k / 2 + 1 { 0 } else { 0x8000 };
        sign(row, Z) ^ sign(column, Y) ^ negate
    }
}

fn matrix_bytes(matrix: Matrix, entry: impl Fn(u32, u32) -> u16) -> Vec<u8> {
    let mut values = vec![0; 2 * matrix.rows as usize * matrix.cols as usize];
    for (r, row) in values
        .chunks_exact_mut(2 * matrix.cols as usize)
        .enumerate()
    {
        for (j, elem) in row.as_chunks_mut::<2>().0.iter_mut().enumerate() {
            let (r, j) = (r as u32, j as u32);
            let value = if matrix.transposed {
                entry(j, r)
            } else {
                entry(r, j)
            };
            elem.copy_from_slice(&value.to_le_bytes());
        }
    }
    values
}

pub(super) fn input(matrix: Matrix, left: bool) -> Result<Vec<u8>> {
    let k = if left {
        matrix.shape().1
    } else {
        matrix.shape().0
    };
    if k > 1 << 24 {
        return Err("inner dimension exceeds the exact FP32 integer range".into());
    }
    Ok(matrix_bytes(matrix, |r, j| 0x3f80 | signs(r, j, left, k)))
}

pub(super) fn expected([a, _, out]: [Matrix; 3]) -> Vec<u8> {
    let magnitude = if a.shape().1.is_multiple_of(2) {
        0x4000
    } else {
        0x3f80
    };
    matrix_bytes(out, |r, j| magnitude | sign(r, X) ^ sign(j, Y))
}

#[cfg(test)]
mod tests {
    use super::*;
    fn values(matrix: Matrix, data: &[u8], i: usize, j: usize) -> f32 {
        let (i, j) = if matrix.transposed { (j, i) } else { (i, j) };
        let offset = 2 * (i * matrix.cols as usize + j);
        f32::from_le_bytes([0, 0, data[offset], data[offset + 1]])
    }

    #[test]
    fn direct_dot_checks_both_transposes_and_cancellation() -> Result<()> {
        for k in [1, 2, 3, 5, 257, 16384] {
            let dst = Matrix::new(0, 3, 4);
            for a in [Matrix::new(0, 3, k), Matrix::new(0, k, 3).transpose()] {
                for b in [Matrix::new(0, k, 4), Matrix::new(0, 4, k).transpose()] {
                    let x = input(a, true)?;
                    let y = input(b, false)?;
                    let out = expected([a, b, dst]);
                    for i in 0..3 {
                        for j in 0..4 {
                            let sum = (0..k as usize)
                                .map(|t| values(a, &x, i, t) * values(b, &y, t, j))
                                .sum::<f32>();
                            assert_eq!(values(dst, &out, i, j), sum);
                        }
                    }
                }
            }
        }
        Ok(())
    }
}
