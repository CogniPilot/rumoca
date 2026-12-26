// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compare isolated cooperative CUDA kernels with the pinned Warp kernels.

use super::{
    Arg, CUdeviceptr, Changes, DOFS, Initial, Inputs, PADDED, Result, SearchKernel, Source,
    contiguous, kernel, world,
};
use crate::CUstream;
use crate::world_count;

mod throughput;

const MATRIX: usize = PADDED * PADDED;
const WIDTHS: [usize; 4] = [MATRIX, DOFS, 1, 1];
const INITIAL_ENTRY: &str =
    "_update_gradient_cholesky_blocked__locals__kernel_ac57c818_cuda_kernel_forward";
const STABLE_ENTRY: &str =
    "_update_gradient_cholesky_blocked_skip_unchanged__locals__kernel_0e742023_cuda_kernel_forward";
const WARMUP: usize = 5;
const SAMPLES: usize = 31;

pub(super) fn compare(source: &Source<'_>, initial: &Initial) -> Result<()> {
    let dimensions = source.upload(&vec![(DOFS as i32).to_le_bytes(); world_count()], 0)?;
    let initial_matrix =
        source.upload(&source.words::<4>("initial_h", world_count() * MATRIX)?, 0)?;
    let initial_outputs = [outputs(source, None)?, outputs(source, None)?];
    let mut first = initial.arguments.to_vec();
    first[1] = world(dimensions, 4);
    first[3] = padded_gradient(source, "initial_grad")?;
    first[4] = super::matrix(initial_matrix);
    measure(
        source,
        "initial",
        world_count(),
        initial.function,
        ("warp_initial_search.cubin", INITIAL_ENTRY),
        &first,
        initial_outputs,
    )?;

    let hessian = source.upload(
        &source.words::<4>("post_line_h", world_count() * MATRIX)?,
        0,
    )?;
    let changes = Changes {
        state: source.upload(
            &source.words::<4>("post_line_state_changed_count", world_count())?,
            0,
        )?,
        quadratic: source.upload(
            &source.words::<4>("post_line_quad_changed_count", world_count())?,
            0,
        )?,
    };
    let next_outputs = [
        outputs(source, Some("initial_hfactor"))?,
        outputs(source, Some("initial_hfactor"))?,
    ];
    let next = initial.stable(
        Inputs {
            hessian,
            gradient: 0,
        },
        changes,
        next_outputs[0],
    );
    let mut arguments = next.arguments.to_vec();
    arguments[1] = world(dimensions, 4);
    arguments[3] = padded_gradient(source, "post_line_grad")?;
    measure(
        source,
        "stable",
        world_count(),
        next.function,
        ("warp_stable_search.cubin", STABLE_ENTRY),
        &arguments,
        next_outputs,
    )?;
    if source.root.join("cached_factor_count.bin").is_file() {
        compare_cached(source, next, dimensions)?;
    }
    if source.root.join("cooperative_search_throughput").is_file() {
        throughput::compare(source, initial)?;
    }
    Ok(())
}

fn compare_cached(
    source: &Source<'_>,
    stable: super::Stable,
    dimensions: CUdeviceptr,
) -> Result<()> {
    let changed = source.upload(&cached_changes(source)?, 0)?;
    let quadratic = source.upload(&vec![[0; 4]; world_count()], 0)?;
    let mut arguments = stable.arguments.to_vec();
    arguments[1] = world(dimensions, 4);
    arguments[3] = padded_gradient(source, "cached_factor_grad")?;
    arguments[5] = world(quadratic, 4);
    arguments[6] = world(changed, 4);
    let outputs = [
        outputs(source, Some("cached_factor_factor"))?,
        outputs(source, Some("cached_factor_factor"))?,
    ];
    measure(
        source,
        "cached",
        world_count(),
        stable.function,
        ("warp_stable_search.cubin", STABLE_ENTRY),
        &arguments,
        outputs,
    )
}

fn cached_changes(source: &Source<'_>) -> Result<Vec<[u8; 4]>> {
    let cases = usize::try_from(i64::from_le_bytes(
        source.words("cached_factor_count", 1)?[0],
    ))?;
    let mut change = vec![[0; 4]; world_count()];
    for state in change
        .get_mut(..cases)
        .ok_or("invalid cached factor witness size")?
    {
        *state = 1_i32.to_le_bytes();
    }
    Ok(change)
}

fn padded_gradient(source: &Source<'_>, field: &str) -> Result<Arg> {
    gradient_for_worlds(source, field, world_count())
}

fn gradient_for_worlds(source: &Source<'_>, field: &str, count: usize) -> Result<Arg> {
    let mut values = Vec::with_capacity(count * PADDED);
    for world in source
        .words::<4>(field, world_count() * DOFS)?
        .as_chunks::<DOFS>()
        .0
        .iter()
        .cycle()
        .take(count)
    {
        values.extend_from_slice(world);
        values.extend([[0; 4]; PADDED - DOFS]);
    }
    let address = source.upload(&values, 0)?;
    Ok(contiguous(address, 4, &[count, PADDED, 1]))
}

fn unseeded_outputs(source: &Source<'_>, count: usize) -> Result<[CUdeviceptr; 4]> {
    Ok([
        source.output(count * MATRIX)?,
        source.output(count * DOFS)?,
        source.output(count)?,
        source.output(count)?,
    ])
}

fn result_arguments(
    count: usize,
    [factor, search, squared, decrement]: [CUdeviceptr; 4],
) -> [Arg; 4] {
    [
        contiguous(factor, 4, &[count, PADDED, PADDED]),
        contiguous(search, 4, &[count, DOFS, 1]),
        contiguous(squared, 4, &[count]),
        contiguous(decrement, 4, &[count]),
    ]
}

fn outputs(source: &Source<'_>, seed: Option<&str>) -> Result<[CUdeviceptr; 4]> {
    let size = world_count() * MATRIX;
    let factor = if let Some(field) = seed {
        source.upload(&source.words::<4>(field, size)?, 0)?
    } else {
        source.output(size)?
    };
    Ok([
        factor,
        source.output(world_count() * DOFS)?,
        source.output(world_count())?,
        source.output(world_count())?,
    ])
}

fn measure(
    source: &Source<'_>,
    label: &str,
    worlds: usize,
    candidate: SearchKernel,
    reference: (&str, &str),
    arguments: &[Arg],
    [actual, expected]: [[CUdeviceptr; 4]; 2],
) -> Result<()> {
    let reference_module = source.device.load_cubin(&source.root.join(reference.0))?;
    let oracle = SearchKernel {
        function: source.device.get_function(reference_module, reference.1)?,
        shared_bytes: super::SHARED,
    };
    let mut candidate_args = arguments.to_vec();
    let mut oracle_args = arguments.to_vec();
    let result_start = arguments.len() - WIDTHS.len();
    candidate_args[result_start..].clone_from_slice(&result_arguments(worlds, actual));
    oracle_args[result_start..].clone_from_slice(&result_arguments(worlds, expected));
    let launch = |entry, args| {
        let stage = kernel(entry, args, &[]);
        unsafe {
            source.device.build_kernel_graph(&[crate::CudaKernelStage {
                grid: [worlds as u32, 1, 1],
                ..stage
            }])
        }
    };
    let candidate = launch(candidate, &candidate_args)?;
    let oracle = launch(oracle, &oracle_args)?;
    let mut timer = source.device.graph_timer()?;
    for _ in 0..WARMUP {
        unsafe { timer.measure(&candidate, CUstream::null())? };
        unsafe { timer.measure(&oracle, CUstream::null())? };
    }
    let mut candidate_times = [0.0; SAMPLES];
    let mut oracle_times = [0.0; SAMPLES];
    for i in 0..SAMPLES {
        candidate_times[i] =
            unsafe { timer.measure(&candidate, CUstream::null())? }.as_secs_f64() * 1e6;
        oracle_times[i] = unsafe { timer.measure(&oracle, CUstream::null())? }.as_secs_f64() * 1e6;
    }
    candidate_times.sort_by(f64::total_cmp);
    oracle_times.sort_by(f64::total_cmp);
    let count = compare_results(source, label, worlds, actual, expected)?;
    println!(
        "Newton {label} Cholesky launch: {count} bitwise values, Rumoca {:.3} us, Warp {:.3} us (median of {SAMPLES}, {worlds} worlds)",
        candidate_times[SAMPLES / 2],
        oracle_times[SAMPLES / 2],
    );
    Ok(())
}

fn compare_results(
    source: &Source<'_>,
    label: &str,
    worlds: usize,
    actual: [CUdeviceptr; 4],
    expected: [CUdeviceptr; 4],
) -> Result<usize> {
    let mut count = 0;
    for (field, width) in WIDTHS.into_iter().enumerate() {
        let bytes = worlds * width * size_of::<f32>();
        let mut actual_values = vec![0; bytes];
        let mut expected_values = vec![0; bytes];
        source
            .device
            .copy_bytes_d2h(&mut actual_values, actual[field])?;
        source
            .device
            .copy_bytes_d2h(&mut expected_values, expected[field])?;
        for (index, (output, reference)) in actual_values
            .as_chunks::<4>()
            .0
            .iter()
            .zip(expected_values.as_chunks::<4>().0)
            .enumerate()
        {
            let cell = index % width;
            if field == 0 && cell / PADDED > cell % PADDED {
                continue;
            }
            if output != reference {
                return Err(format!("isolated {label} Cholesky field {field} differs in world {} cell {cell}: {output:02x?} vs {reference:02x?}", index / width).into());
            }
            count += 1;
        }
    }
    Ok(count)
}
