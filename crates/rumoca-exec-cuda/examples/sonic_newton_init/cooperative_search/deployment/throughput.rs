// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Repeat the captured Newton systems to fill the GPU at a training batch size.

use super::super::LANES;
use super::{
    Arg, CUdeviceptr, DOFS, INITIAL_ENTRY, Initial, MATRIX, PADDED, Result, STABLE_ENTRY, Source,
    cached_changes, contiguous, gradient_for_worlds, measure, result_arguments, unseeded_outputs,
};
use crate::warp_abi::domain;
use crate::world_count;

const WORLDS: usize = 8192;

pub(super) fn compare(source: &Source<'_>, search: &Initial) -> Result<()> {
    let active = source.words::<8>("nefc", world_count())?;
    let done: Vec<_> = active
        .iter()
        .cycle()
        .take(WORLDS)
        .map(|&rows| [u8::from(i64::from_le_bytes(rows) == 0)])
        .collect();
    let common = [
        domain(&[WORLDS], LANES as usize),
        contiguous(
            source.upload(&vec![(DOFS as i32).to_le_bytes(); WORLDS], 0)?,
            4,
            &[WORLDS],
        ),
        contiguous(source.upload(&done, 0)?, 1, &[WORLDS]),
    ];
    let hessian = source.upload(&repeated_matrix(source, "initial_h")?, 0)?;
    let outputs = [
        unseeded_outputs(source, WORLDS)?,
        unseeded_outputs(source, WORLDS)?,
    ];
    let mut initial = common.to_vec();
    initial.extend([
        gradient_for_worlds(source, "initial_grad", WORLDS)?,
        contiguous(hessian, 4, &[WORLDS, PADDED, PADDED]),
    ]);
    initial.extend(result_arguments(WORLDS, outputs[0]));
    measure(
        source,
        "initial throughput",
        WORLDS,
        search.function,
        ("warp_initial_search.cubin", INITIAL_ENTRY),
        &initial,
        outputs,
    )?;
    // Initial factorization seeds each engine's own stable-search buffers.
    source.device.copy_bytes_h2d(
        hessian,
        repeated_matrix(source, "post_line_h")?.as_flattened(),
    )?;
    let stable = compare_stable(source, search, &common, hessian, outputs)?;
    if source.root.join("cached_factor_count.bin").is_file() {
        compare_cached(source, search, stable, outputs)?;
    }
    Ok(())
}

fn compare_stable(
    source: &Source<'_>,
    search: &Initial,
    common: &[Arg],
    hessian: CUdeviceptr,
    outputs: [[CUdeviceptr; 4]; 2],
) -> Result<Vec<Arg>> {
    let state = source.words::<4>("post_line_state_changed_count", world_count())?;
    let quadratic = source.words::<4>("post_line_quad_changed_count", world_count())?;
    let mut stable = common.to_vec();
    stable.extend([
        gradient_for_worlds(source, "post_line_grad", WORLDS)?,
        contiguous(hessian, 4, &[WORLDS, PADDED, PADDED]),
        row_counts(source, &quadratic)?,
        row_counts(source, &state)?,
    ]);
    stable.extend(result_arguments(WORLDS, outputs[0]));
    measure(
        source,
        "stable throughput",
        WORLDS,
        search.stable,
        ("warp_stable_search.cubin", STABLE_ENTRY),
        &stable,
        outputs,
    )?;
    Ok(stable)
}

fn compare_cached(
    source: &Source<'_>,
    search: &Initial,
    mut stable: Vec<Arg>,
    outputs: [[CUdeviceptr; 4]; 2],
) -> Result<()> {
    let factor = repeated_matrix(source, "cached_factor_factor")?;
    for result in outputs {
        source
            .device
            .copy_bytes_h2d(result[0], factor.as_flattened())?;
    }
    stable[3] = gradient_for_worlds(source, "cached_factor_grad", WORLDS)?;
    stable[5] = row_counts(source, &[[0; 4]])?;
    stable[6] = row_counts(source, &cached_changes(source)?)?;
    // The cached witness only advances worlds with a captured cached factor.
    // Seed its other outputs separately from the stable replay.
    let cached = [
        cached_outputs(source, outputs[0][0])?,
        cached_outputs(source, outputs[1][0])?,
    ];
    measure(
        source,
        "cached throughput",
        WORLDS,
        search.stable,
        ("warp_stable_search.cubin", STABLE_ENTRY),
        &stable,
        cached,
    )
}

fn cached_outputs(source: &Source<'_>, factor: CUdeviceptr) -> Result<[CUdeviceptr; 4]> {
    Ok([
        factor,
        source.output(WORLDS * DOFS)?,
        source.output(WORLDS)?,
        source.output(WORLDS)?,
    ])
}

fn repeated_matrix(source: &Source<'_>, field: &str) -> Result<Vec<[u8; 4]>> {
    Ok(source
        .words::<4>(field, world_count() * MATRIX)?
        .into_iter()
        .cycle()
        .take(WORLDS * MATRIX)
        .collect())
}

fn row_counts(source: &Source<'_>, witness: &[[u8; 4]]) -> Result<Arg> {
    let repeated: Vec<_> = witness.iter().copied().cycle().take(WORLDS).collect();
    Ok(contiguous(source.upload(&repeated, 0)?, 4, &[WORLDS]))
}
