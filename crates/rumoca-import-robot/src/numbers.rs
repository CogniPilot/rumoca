// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use anyhow::{Context, Result, ensure};

pub fn real(value: &str) -> Result<f64> {
    let x = value
        .trim()
        .parse::<f64>()
        .with_context(|| format!("invalid number {value:?}"))?;
    ensure!(x.is_finite(), "nonfinite value {value:?}");
    Ok(x)
}

pub fn parse<const N: usize>(value: &str) -> Result<[f64; N]> {
    let mut values = value.split_whitespace();
    let mut result = [0.; N];
    for slot in &mut result {
        *slot = real(
            values
                .next()
                .with_context(|| format!("expected {N} entries in {value:?}"))?,
        )?;
    }
    ensure!(values.next().is_none(), "expected {N} entries in {value:?}");
    Ok(result)
}

pub fn vector<const N: usize>(value: Option<&str>, default: [f64; N]) -> Result<[f64; N]> {
    value.map(parse).unwrap_or(Ok(default))
}

pub fn scalar(value: Option<&str>, default: f64) -> Result<f64> {
    value.map(real).unwrap_or(Ok(default))
}
