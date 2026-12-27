// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compare the actual update (not the much larger initial parameters) and
//! the two uncorrected Adam moments with an independent optimizer trace.

use super::{
    Ptr, Result,
    sample::{Sample, floats},
    storage::Storage,
};
use rumoca_exec_cuda::CudaDriver;
use std::path::Path;

#[derive(Default, Debug)]
struct Difference {
    max: f64,
    square: f64,
    actual: f64,
    reference: f64,
    dot: f64,
}

impl Difference {
    fn measure(x: &[f32], y: &[f32], base: Option<&[f32]>) -> Result<Self> {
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

    fn report(&self, label: &str, tolerance: f64) -> bool {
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

fn check_state(driver: &CudaDriver, store: &Storage) -> Result<()> {
    let mut state = [0u8; 24];
    driver.copy_bytes_d2h(&mut state, store.state)?;
    let code = u32::from_le_bytes(state[20..].try_into()?);
    if code != 0 {
        return Err(format!("operator error {code:#x}").into());
    }
    Ok(())
}

pub(super) struct Checks<'a> {
    pub(super) driver: &'a CudaDriver,
    pub(super) store: &'a Storage,
    pub(super) sample: &'a Sample,
    pub(super) dir: &'a Path,
}

impl Checks<'_> {
    fn compare(&self, file: &str, addr: Ptr, base: Option<&[f32]>, tol: f64) -> Result<bool> {
        let count = self.sample.initial.len();
        let expected = floats(self.dir, file, Some(count))?;
        let mut actual = vec![0f32; count];
        self.driver.copy_d2h(&mut actual, addr)?;
        Ok(Difference::measure(&actual, &expected, base)?.report(file, tol))
    }

    pub(super) fn gradient(&self) -> Result<bool> {
        check_state(self.driver, self.store)?;
        self.compare("gradient", self.store.grad, None, 0.01)
    }

    pub(super) fn optimizer(&self) -> Result<bool> {
        check_state(self.driver, self.store)?;
        let mut losses = vec![0f32; self.sample.rates.len()];
        self.driver.copy_d2h(&mut losses, self.store.losses)?;
        let mean = losses.iter().sum::<f32>() / losses.len() as f32;
        let reference = floats(self.dir, "loss", Some(1))?;
        println!("loss={mean:.10e} reference={:.10e}", reference[0]);
        let mut valid = Difference::measure(&[mean], &reference, None)?.report("loss", 0.001);
        valid &= self.compare("after", self.store.params, Some(&self.sample.initial), 0.01)?;
        valid &= self.compare("mu", self.store.first, None, 0.01)?;
        valid &= self.compare("nu", self.store.second, None, 0.01)?;
        Ok(valid)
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
