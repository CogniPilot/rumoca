// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Report numerical sensitivity to ordering on identical captured intervals.
pub(super) mod forward;
pub(super) mod gradient;
pub(super) mod task;

use super::{CONTACTS, Capture, N, Path, Result, compare_scene, field};
use std::ops::Range;

#[derive(Default, Debug)]
struct ErrorNorm {
    changed: usize,
    reference_squared: f64,
    error_squared: f64,
    max: f64,
    row: usize,
    column: usize,
}

impl ErrorNorm {
    fn add(&mut self, row: usize, reference: &[f32], actual: &[f32]) {
        assert_eq!(reference.len(), actual.len());
        let differs = reference
            .iter()
            .zip(actual)
            .position(|(x, y)| x.to_bits() != y.to_bits());
        if let Some(column) = differs {
            if self.changed == 0 {
                self.row = row;
                self.column = column;
            }
            self.changed += 1;
        }
        for (k, (&x, &y)) in reference.iter().zip(actual).enumerate() {
            let error = f64::from(y) - f64::from(x);
            self.reference_squared += f64::from(x).powi(2);
            self.error_squared += error * error;
            if error.abs() > self.max {
                self.max = error.abs();
                self.row = row;
                self.column = k;
            }
        }
    }

    fn relative(&self) -> f64 {
        (self.error_squared / self.reference_squared.max(f64::MIN_POSITIVE)).sqrt()
    }

    fn report(&self, name: &str) {
        println!(
            "{name}: {}/{} samples changed, relative L2 {:.6e}, peak {:.6e} at [{},{}]",
            self.changed,
            N,
            self.relative(),
            self.max,
            self.row,
            self.column
        );
    }
}

fn compare_field(
    reference: &[f32],
    actual: &[f32],
    width: usize,
    range: Range<usize>,
) -> ErrorNorm {
    let mut norm = ErrorNorm::default();
    for (row, (x, y)) in reference
        .chunks_exact(width)
        .zip(actual.chunks_exact(width))
        .enumerate()
    {
        norm.add(row, &x[range.clone()], &y[range.clone()]);
    }
    norm
}

fn interval(reference: &[f32], actual: &[f32], ticks: usize) {
    let grad = 125 + ticks * 4;
    let width = grad + 113;
    println!("NablaEngine default vs ordered, {ticks} physics tick(s)");
    for (label, range) in [
        ("q", 0..43),
        ("v", 43..84),
        ("warm", 84..125),
        ("solver counters", 125..grad),
        ("dq", grad..grad + 43),
        ("dv", grad + 43..grad + 84),
        ("du", grad + 84..width),
    ] {
        compare_field(reference, actual, width, range).report(label);
    }
}

pub(super) fn contrast(dir: &Path, data: &Capture) -> Result<Capture> {
    let companion = dir.join("ordered");
    let other = Capture::read(&companion)?;
    let mut rows = Vec::with_capacity(N * (1 + 9 * CONTACTS));
    for (one, points) in other
        .one
        .as_chunks::<242>()
        .0
        .iter()
        .zip(other.contacts.as_chunks::<{ 9 * CONTACTS }>().0)
    {
        rows.push(one[126]);
        rows.extend_from_slice(points);
    }
    println!("Upstream contact order control");
    compare_scene(data, &rows, false)?;
    interval(&data.one, &other.one, 1);
    interval(
        &field(dir, "step4", N * 254)?,
        &field(&companion, "step4", N * 254)?,
        4,
    );
    Ok(other)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn exact_comparison_detects_signed_zero_without_inflating_norm() {
        let norm = compare_field(&[2.0, 0.0], &[2.0, -0.0], 2, 0..2);
        assert_eq!((norm.changed, norm.row, norm.column), (1, 0, 1));
        assert_eq!(norm.relative(), 0.0);
    }

    #[test]
    fn relative_error_uses_only_requested_columns() {
        let norm = compare_field(&[10., 3., 9., 4.], &[11., 6., 9., 4.], 2, 1..2);
        assert_eq!((norm.changed, norm.row, norm.column), (1, 0, 0));
        assert!((norm.relative() - 0.6).abs() < 1e-12);
    }
}
