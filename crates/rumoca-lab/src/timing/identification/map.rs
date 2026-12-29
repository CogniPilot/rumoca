// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{Result, chain_probe as probe};

pub(crate) const SCALE: f64 = 0.9999;
pub(crate) const OFFSET: f64 = 0.0002;

pub(crate) fn inputs(n: usize) -> Vec<f64> {
    (0..n).map(|i| (i * 31 % 8191) as f64 / 8192.).collect()
}

#[inline(never)]
pub(crate) fn cpu_map(input: &[f64], out: &mut [f64], depth: usize) -> Result<()> {
    if input.len() != out.len() {
        return Err("map size changed".into());
    }
    for (&x, y) in input.iter().zip(out.iter_mut()) {
        (*y,) = probe::apply(x, SCALE, OFFSET, depth as f64)
            .map_err(|_| "Modelica map evaluation failed")?;
    }
    Ok(())
}
