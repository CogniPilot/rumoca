// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::Result;

#[derive(Default, Debug)]
pub(crate) struct Difference {
    max: f64,
    square: f64,
    actual: f64,
    reference: f64,
    dot: f64,
}

impl Difference {
    pub(crate) fn measure(x: &[f32], y: &[f32], base: Option<&[f32]>) -> Result<Self> {
        if x.len() != y.len() || x.is_empty() || base.is_some_and(|b| b.len() != x.len()) {
            return Err("different vector lengths".into());
        }
        let mut d = Self::default();
        for (i, (&a, &b)) in x.iter().zip(y).enumerate() {
            let z = base.map_or(0., |v| f64::from(v[i]));
            let u = f64::from(a) - z;
            let v = f64::from(b) - z;
            if !(u.is_finite() && v.is_finite()) {
                return Err(format!("nonfinite value at {i}").into());
            }
            d.max = d.max.max((u - v).abs());
            d.square += (u - v) * (u - v);
            d.actual += u * u;
            d.reference += v * v;
            d.dot += u * v;
        }
        Ok(d)
    }

    fn relative(&self) -> f64 {
        if self.square == 0. {
            0.
        } else {
            self.square.sqrt() / self.reference.sqrt()
        }
    }

    pub(crate) fn report(&self, label: &str, tolerance: f64) -> bool {
        let cosine = if self.square == 0. {
            1.
        } else if self.dot == 0. {
            0.
        } else {
            self.dot / (self.actual * self.reference).sqrt()
        };
        let relative = self.relative();
        println!(
            "check={label} max_abs={:.8e} l2_relative={relative:.8e} cosine={cosine:.9} limit={tolerance:.4}",
            self.max
        );
        relative <= tolerance
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn compare_displacement() {
        let delta = Difference::measure(&[10_002.], &[10_001.], Some(&[10_000.])).unwrap();
        assert_eq!(delta.relative(), 1.);
        assert!(
            Difference::measure(&[1.], &[0.], None)
                .unwrap()
                .relative()
                .is_infinite()
        );
        assert_eq!(
            Difference::measure(&[0.], &[0.], None).unwrap().relative(),
            0.
        );
        assert!(Difference::measure(&[f32::NAN], &[1.], None).is_err());
    }
}
