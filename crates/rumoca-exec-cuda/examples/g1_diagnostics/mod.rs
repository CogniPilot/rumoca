// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Isolate single-step differences from propagation through the four-step interval.
//! Every comparison uses the pre-step state from the reference, including its warm start.

pub(super) mod control;
mod geometry;

use super::{
    Args, CUfunction, CudaDriver, LIMITS, PHYSICAL, Q, Reference, Result, STRIDE, TICKS, TRACE, V,
    execute, field, tick_check, worst,
};
pub(super) use geometry::GEOMETRY;
use std::{fs, path::Path};

const CONTACTS: usize = 64;
const MANIFOLD: usize = STRIDE + V;
const ROWS: usize = 192;
const WEIGHT: usize = MANIFOLD + 3 * CONTACTS;
pub(super) const STEP: usize = WEIGHT + ROWS * 2;
const TRIANGLE: usize = V * (V + 1) / 2;
pub(super) const SMOOTH: usize = V * 2 + TRIANGLE;
pub(super) const NEWTON: usize = 2 * SMOOTH;

// Flatten [world, tick, component] to one independent batch row per tick.
// Controls and model randomizations are constant across the four rows.
fn prior(initial: &[f32], ticks: &[f32], start: usize, width: usize) -> Result<Vec<f32>> {
    if initial.len() * TRACE != ticks.len() * width
        || start + width > PHYSICAL
        || !ticks.len().is_multiple_of(TRACE)
        || width == 0
    {
        return Err("invalid G1 per-tick state shape".into());
    }
    let mut result = Vec::with_capacity(initial.len() * TICKS);
    for (input, trace) in initial
        .chunks_exact(width)
        .zip(ticks.as_chunks::<TRACE>().0.iter())
    {
        result.extend_from_slice(input);
        for step in trace.as_chunks::<STRIDE>().0.iter().take(TICKS - 1) {
            result.extend_from_slice(&step[start..start + width]);
        }
    }
    Ok(result)
}

fn held(input: Vec<f32>, width: usize) -> Vec<f32> {
    input
        .chunks_exact(width)
        .flat_map(|s| s.repeat(TICKS))
        .collect()
}

fn load_inputs(dir: &Path, item: &Reference, n: usize) -> Result<[Vec<f32>; 6]> {
    Ok([
        prior(&field(dir, "q", n * Q)?, &item.ticks, 0, Q)?,
        prior(&field(dir, "v", n * V)?, &item.ticks, Q, V)?,
        prior(&field(dir, "w", n * V)?, &item.ticks, Q + V, V)?,
        held(field(dir, "u", n * 29)?, 29),
        held(field(dir, "friction", n)?, 1),
        held(field(dir, "com", n * 3)?, 3),
    ])
}

type Contact = (i32, i32);

fn validate(id: Contact, active: bool) -> Result<()> {
    let valid = if active {
        (0..502).contains(&id.0) && (0..2).contains(&id.1)
    } else {
        id == (-1, -1)
    };
    if !valid {
        return Err(format!("invalid contact {id:?}, active={active}").into());
    }
    Ok(())
}

fn identities(row: &[f32], reference: &[i32], count: usize) -> Result<(bool, bool)> {
    let mut expected = Vec::with_capacity(CONTACTS);
    let mut actual = Vec::with_capacity(CONTACTS);
    for (index, (point, pair)) in row[MANIFOLD..WEIGHT]
        .as_chunks::<3>()
        .0
        .iter()
        .zip(reference.as_chunks::<2>().0.iter())
        .enumerate()
    {
        if point[0].fract() != 0. || point[1].fract() != 0. || !point[2].is_finite() {
            return Err("invalid G1 contact identity or distance".into());
        }
        let a = (point[0] as i32, point[1] as i32);
        let b = (pair[0], pair[1]);
        validate(a, index < row[PHYSICAL + 1] as usize)?;
        validate(b, index < count)?;
        if a.0 >= 0 {
            actual.push(a);
        }
        if b.0 >= 0 {
            expected.push(b);
        }
    }
    let ordered = actual == expected;
    actual.sort_unstable();
    expected.sort_unstable();
    Ok((ordered, actual == expected))
}

fn check_contacts(name: &str, dir: &Path, state: &[f32], ticks: &[f32]) -> Result<bool> {
    let raw = fs::read(dir.join("pairs.bin"))?;
    let count = ticks.len() / STRIDE;
    if raw.len() != count * CONTACTS * 2 * 4 || state.len() != count * STEP {
        return Err("wrong number of G1 contact identity records".into());
    }
    let reference: Vec<_> = raw
        .as_chunks::<4>()
        .0
        .iter()
        .copied()
        .map(i32::from_le_bytes)
        .collect();
    let mut unordered = 0;
    let mut mismatched = 0;
    for (i, (row, pairs)) in state
        .as_chunks::<STEP>()
        .0
        .iter()
        .zip(reference.as_chunks::<{ 2 * CONTACTS }>().0.iter())
        .enumerate()
    {
        let n = ticks[i * STRIDE + PHYSICAL + 1] as usize;
        let (same_order, same_set) = identities(row, pairs, n)?;
        unordered += usize::from(!same_order);
        mismatched += usize::from(!same_set);
    }
    println!(
        "{name}: isolated contact ID/slot mismatches, {mismatched}/{count} sets, {unordered}/{count} ordered lists"
    );
    Ok(mismatched == 0)
}

fn check_rows(name: &str, dir: &Path, state: &[f32], ticks: &[f32]) -> Result<bool> {
    let count = ticks.len() / STRIDE;
    let expected = field(dir, "rows", count * ROWS * 2)?;
    let mut exact = true;
    for (start, quantity) in [(0, "weight"), (ROWS, "target acceleration")] {
        let mut native = Vec::new();
        let mut target = Vec::new();
        for (i, row) in state.as_chunks::<STEP>().0.iter().enumerate() {
            let n = ticks[i * STRIDE + PHYSICAL + 2];
            if n.fract() != 0. || !(0.0..=ROWS as f32).contains(&n) {
                return Err("invalid G1 row count in reference".into());
            }
            let n = n as usize;
            let offset = i * 2 * ROWS + start;
            native.extend_from_slice(&row[WEIGHT + start..WEIGHT + start + n]);
            target.extend_from_slice(&expected[offset..offset + n]);
        }
        if !target.is_empty() {
            let key = format!("{name} Nabla {quantity}, active rows in original order");
            exact &= compare_values(&key, &native, &target, 1)?;
        }
    }
    Ok(exact)
}

fn compare_values(label: &str, native: &[f32], expected: &[f32], width: usize) -> Result<bool> {
    let (peak, index) = worst(native, expected)?;
    let different = native
        .iter()
        .zip(expected)
        .filter(|(a, b)| a.to_bits() != b.to_bits())
        .count();
    println!(
        "{label}, {different}/{} different FP32 values, peak |Δ|={peak:.6e} at row {}, column {}",
        expected.len(),
        index / width,
        index % width
    );
    Ok(different == 0)
}

fn smooth(args: &Args, name: &str, state: &[f32]) -> Result<()> {
    let n = args.worlds as usize;
    let warp = args
        .warp_reference
        .as_ref()
        .ok_or("missing Warp capture")?
        .join(name);
    let reference = field(&warp, "smooth", n * TICKS * V * 2)?;
    let folder = args.reference.join(name);
    let factors = field(&folder, "implicit", n * TICKS * TRIANGLE)?;
    let stages = if folder.join("smooth.bin").try_exists()? {
        Some(field(&folder, "smooth", n * TICKS * V * 2)?)
    } else {
        None
    };
    // Only the first step starts at identical coordinates in the two captures.
    // Every step of the native diagnostic restarts from Nabla's recorded state.
    let mut exact = true;
    for (start, label) in [(0, "force"), (V, "acceleration")] {
        if let Some(split) = &stages {
            let column = |values: &[f32], stride: usize| {
                values
                    .chunks_exact(stride)
                    .flat_map(|row| row[start..start + V].iter().copied())
                    .collect::<Vec<_>>()
            };
            exact &= compare_values(
                &format!("{name} Nabla smooth {label}, all world-ticks"),
                &column(state, SMOOTH),
                &column(split, V * 2),
                V,
            )?;
        }
        let first = |values: &[f32], stride: usize| {
            values
                .chunks_exact(TICKS * stride)
                .flat_map(|record| record[start..start + V].iter().copied())
                .collect::<Vec<_>>()
        };
        exact &= compare_values(
            &format!("{name} Warp smooth {label} tick 1"),
            &first(state, SMOOTH),
            &first(&reference, V * 2),
            V,
        )?;
    }
    let lower: Vec<_> = state
        .as_chunks::<SMOOTH>()
        .0
        .iter()
        .flat_map(|row| row[2 * V..].iter().copied())
        .collect();
    exact &= compare_values(
        &format!("{name} Nabla implicit factor, all world-ticks"),
        &lower,
        &factors,
        TRIANGLE,
    )?;
    if !exact {
        return Err("smooth stages are not bitwise equal".into());
    }
    Ok(())
}

fn newton(dir: &Path, name: &str, state: &[f32]) -> Result<()> {
    let expected = field(dir, "newton", state.len())?;
    let mut matched = true;
    for (budget, base) in [(1, 0), (2, SMOOTH)] {
        for (label, offset, width) in [
            ("Newton factor", 2 * V, TRIANGLE),
            ("acceleration", 0, V),
            ("damped acceleration", V, V),
        ] {
            let start = offset + base;
            let select = |values: &[f32]| -> Vec<f32> {
                values
                    .as_chunks::<NEWTON>()
                    .0
                    .iter()
                    .flat_map(|row| row[start..start + width].iter().copied())
                    .collect()
            };
            matched &= compare_values(
                &format!("{name} Nabla iteration budget {budget} {label}"),
                &select(state),
                &select(&expected),
                width,
            )?;
        }
    }
    if !matched {
        return Err("initial Newton stages are not bitwise equal".into());
    }
    Ok(())
}

pub(super) fn check(
    driver: &CudaDriver,
    kernel: CUfunction,
    args: &Args,
    name: &str,
    item: &Reference,
) -> Result<()> {
    let dir = args.reference.join(name);
    let n = args.worlds as usize;
    let inputs = load_inputs(&dir, item, n)?;
    let (state, status, _) = execute(driver, kernel, args, name, inputs)?;
    if status.iter().any(|&code| code != 0) || state.iter().any(|x| !x.is_finite()) {
        return Err("device status error or nonfinite isolated step".into());
    }
    if args.contact_check {
        return geometry::check(&dir, name, &state, &item.ticks);
    }
    if args.smooth_check {
        return smooth(args, name, &state);
    }
    if args.newton_check {
        return newton(&dir, name, &state);
    }
    let ticks: Vec<_> = state
        .as_chunks::<STEP>()
        .0
        .iter()
        .flat_map(|s| &s[..STRIDE])
        .copied()
        .collect();
    let advanced: Vec<_> = state
        .as_chunks::<STEP>()
        .0
        .iter()
        .flat_map(|s| &s[STRIDE..MANIFOLD])
        .copied()
        .collect();
    let mut passed = true;
    for tick in 0..TICKS {
        passed &= tick_check(name, &ticks, item, tick)?;
    }
    let expected = field(&dir, "advanced", n * TICKS * V)?;
    let (peak, index) = worst(&advanced, &expected)?;
    println!(
        "{name}: isolated damped acceleration peak |Δ|={peak:.5e} at world {}, tick {}, DOF {}",
        index / V / TICKS,
        index / V % TICKS + 1,
        index % V
    );
    passed &= peak <= LIMITS[2];
    passed &= check_contacts(name, &dir, &state, &item.ticks)?;
    if dir.join("rows.bin").try_exists()? {
        passed &= check_rows(name, &dir, &state, &item.ticks)?;
    }
    if !passed {
        return Err("isolated step gate failed".into());
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn inputs_use_previous_tick_and_never_cross_worlds() {
        let mut states = vec![0.; 2 * TRACE];
        for (i, row) in states.chunks_exact_mut(STRIDE).enumerate() {
            row[Q + V] = (i + 1) as f32;
        }
        let initial = [-1., -2.];
        assert_eq!(
            prior(&initial, &states, Q + V, 1).unwrap(),
            [-1., 1., 2., 3., -2., 5., 6., 7.]
        );
        assert_eq!(
            held(initial.to_vec(), 1),
            [-1., -1., -1., -1., -2., -2., -2., -2.]
        );
        assert!(prior(&initial, &states[..TRACE], Q + V, 1).is_err());
        assert!(prior(&initial, &states, PHYSICAL, 1).is_err());
    }

    #[test]
    fn checks_identity_even_when_counts_agree() {
        let mut row = vec![0.; STEP];
        row[PHYSICAL + 1] = 2.;
        row[MANIFOLD..].fill(-1.);
        row[MANIFOLD..MANIFOLD + 6].copy_from_slice(&[52., 0., -0.01, 52., 1., -0.02]);
        let mut pairs = [-1; 2 * CONTACTS];
        pairs[..4].copy_from_slice(&[52, 0, 52, 1]);
        assert_eq!(identities(&row, &pairs, 2).unwrap(), (true, true));
        pairs.swap(1, 3);
        assert_eq!(identities(&row, &pairs, 2).unwrap(), (false, true));
        pairs[0] = 53;
        assert_eq!(identities(&row, &pairs, 2).unwrap(), (false, false));
        pairs[0] = -1;
        assert!(identities(&row, &pairs, 2).is_err());
    }
}
