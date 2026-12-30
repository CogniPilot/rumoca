// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! One action held for four physics ticks, with an independent first-tick tape check.
use super::{Capture, ErrorNorm, N, Path, Result, field};
use crate::g1_plant::{Pool, Scene};
use rumoca_exec_cuda::{
    CUdeviceptr, CUmodule, CUstream, CudaDriver, CudaKernelArgument as Arg, CudaKernelStage,
    CudaStagePair, StagePairBuffers,
};

const STATE: usize = 129;
const TICKS: usize = 4;
const ORDER: usize = Scene::new(true).velocity();
const TRIANGLE: usize = ORDER * (ORDER + 1) / 2;
const WORDS: usize = TRIANGLE + ORDER;
const CASES: usize = 4;
const _: () = assert!(ORDER >= 36 && ORDER <= 41);

fn factor_cases() -> [[f32; WORDS]; CASES] {
    let lower = |i: usize, j: usize| i * (i + 1) / 2 + j;
    let mut cases = [[0.0; WORDS]; CASES];
    for row in &mut cases {
        for i in 0..ORDER {
            row[lower(i, i)] = 1.0;
        }
    }
    // The first pivot has a zero-coefficient self update. The last
    // belongs to the high block and must retain the sign of zero.
    cases[0][TRIANGLE] = -0.0;
    cases[1][WORDS - 1] = -0.0;
    // Row 31 first rounds -min_subnormal * 0.25 to -0. The next
    // coefficient is -0 on tape but +0 in the published lane's copy.
    cases[2][lower(ORDER - 1, 31)] = f32::from_bits(1);
    cases[2][lower(ORDER - 2, 31)] = -0.0;
    cases[2][WORDS - 1] = 0.25;
    cases[2][WORDS - 2] = 1.0;
    // The leading rows cross two column buffers before the reverse sweep.
    // Distinguish every lane's RHS and vary its exactly representable scale.
    for i in 0..ORDER {
        cases[3][lower(i, i)] = [1.0, 4.0, 16.0][i % 3];
        cases[3][TRIANGLE + i] = (i + 1) as f32;
    }
    cases
}

fn check_factor_order(driver: &CudaDriver, module: CUmodule) -> Result<()> {
    let name = "scene_factor_solve";
    if !driver.has_function(module, name)? {
        println!("Older module without the signed-zero factor probe");
        return Ok(());
    }
    let mut actual = factor_cases();
    let mut expected = actual;
    expected[0][TRIANGLE] = 0.0;
    expected[2][TRIANGLE + 31] = -0.0;
    for i in 0..ORDER {
        let diagonal = i * (i + 1) / 2 + i;
        expected[3][TRIANGLE + i] /= actual[3][diagonal];
        expected[3][diagonal] = actual[3][diagonal].sqrt();
    }
    let mut pool = Pool::new(driver, CASES);
    let rows = pool.rows(size_of::<[f32; WORDS]>())?;
    driver.copy_h2d(rows, actual.as_flattened())?;
    let stage = CudaKernelStage {
        function: driver.get_function(module, name)?,
        grid: [CASES as u32, 1, 1],
        block: [32, 1, 1],
        shared_bytes: 0,
        arguments: &[Arg::Address(rows), Arg::Unsigned(ORDER as u32)],
        predecessors: &[],
    };
    // SAFETY: one warp per packed triangle and RHS. The entry checks
    // the order before indexing, and the pool outlives the graph.
    let probe = unsafe { driver.build_kernel_graph(&[stage])? };
    unsafe { probe.enqueue(CUstream::null())? };
    driver.synchronize()?;
    driver.copy_d2h(actual.as_flattened_mut(), rows)?;
    for (i, (x, y)) in actual
        .as_flattened()
        .iter()
        .zip(expected.as_flattened())
        .enumerate()
    {
        if x.to_bits() != y.to_bits() {
            return Err(format!(
                "factor order case {} at word {}: got {:08x}, expected {:08x}",
                i / WORDS,
                i % WORDS,
                x.to_bits(),
                y.to_bits()
            )
            .into());
        }
    }
    println!("Signed-zero factor checks passed at order {ORDER}");
    Ok(())
}

fn factors(
    driver: &CudaDriver,
    module: CUmodule,
    pair: CudaStagePair,
    buffers: &StagePairBuffers<'_>,
    dir: &Path,
) -> Result<()> {
    const WIDTH: usize = 2 * 861 + 41 + 320;
    let one = StagePairBuffers {
        states: &buffers.states[..1],
        ..*buffers
    };
    // SAFETY: identical launch layout to the four-tick replay, stopping before the
    // second tick reuses the workspace. The probe reads only the first tick.
    let graph = unsafe { pair.build(driver, N as u32, &one)? };
    unsafe { graph.enqueue(CUstream::null())? };
    driver.synchronize()?;
    check_status(driver, buffers.status)?;
    let out = driver.alloc::<f32>(N * WIDTH)?;
    let stage = CudaKernelStage {
        function: driver.get_function(module, "scene_factors")?,
        grid: [N as u32, 1, 1],
        block: [32, 1, 1],
        shared_bytes: 0,
        arguments: &[Arg::Address(buffers.exchange), Arg::Address(out)],
        predecessors: &[],
    };
    // SAFETY: one warp per exchange and a complete output row of WIDTH floats.
    let probe = unsafe { driver.build_kernel_graph(&[stage])? };
    unsafe { probe.enqueue(CUstream::null())? };
    driver.synchronize()?;
    let mut actual = vec![0.0_f32; N * WIDTH];
    driver.copy_d2h(&mut actual, out)?;
    driver.free(out)?;
    if !actual.iter().all(|x| x.is_finite()) {
        return Err("non-finite factor trace".into());
    }
    let implicit = field(dir, "implicit", N * 902)?;
    let constraint = field(dir, "constraint", N * 1181)?;
    let mut different = 0;
    for (label, expected, skip, count, len, base) in [
        ("L_Q", &implicit, 0, 861, 902, 0),
        ("a_adv robot", &implicit, 861, 35, 902, 861),
        ("a_adv load", &implicit, 896, 6, 902, 896),
        ("L_H", &constraint, 0, 861, 1181, 902),
        ("active rows", &constraint, 861, 320, 1181, 1763),
    ] {
        let mut norm = ErrorNorm::default();
        for (i, (x, y)) in expected
            .chunks_exact(len)
            .zip(actual.as_chunks::<WIDTH>().0)
            .enumerate()
        {
            norm.add(i, &x[skip..skip + count], &y[base..base + count]);
        }
        norm.report(label);
        different += norm.changed;
        if norm.changed != 0 {
            println!(
                "reference {:.8e}, native {:.8e}",
                expected[norm.row * len + skip + norm.column],
                actual[norm.row * WIDTH + base + norm.column]
            );
        }
    }
    if different != 0 {
        return Err("first-tick solver tape differs".into());
    }
    Ok(())
}

pub(super) fn check_status(driver: &CudaDriver, status: CUdeviceptr) -> Result<()> {
    crate::carry::status(driver, status, N)
}

fn execute(
    driver: &CudaDriver,
    module: CUmodule,
    data: &Capture,
    dir: &Path,
) -> Result<[Vec<f32>; TICKS]> {
    let pair = driver.bind_stage_pair(module, "G1Carry")?;
    check_factor_order(driver, module)?;
    let worlds = N as u32;
    let friction = driver.alloc::<f32>(N)?;
    let offset = driver.alloc::<f32>(N * 3)?;
    driver.copy_h2d(friction, &vec![1.0_f32; N])?;
    driver.copy_h2d(offset, &vec![0.0_f32; N * 3])?;
    let inputs = [
        data.upload(driver, 0, 43)?,
        data.upload(driver, 43, 41)?,
        data.upload(driver, 84, 41)?,
        data.upload(driver, 125, 29)?,
        friction,
        offset,
    ];
    let mut result = std::array::from_fn::<_, TICKS, _>(|_| vec![f32::NAN; N * STATE]);
    let mut states = Vec::new();
    for values in &result {
        let ptr = driver.alloc::<f32>(N * STATE)?;
        driver.copy_h2d(ptr, values)?;
        states.push(ptr);
    }
    let exchange = driver.alloc_bytes(pair.exchange_bytes(worlds, TICKS)?)?;
    let status = driver.alloc_bytes(N * 4)?;
    driver.copy_bytes_h2d(status, &vec![0xff; N * 4])?;
    let buffers = StagePairBuffers {
        inputs: &inputs,
        states: &states,
        exchange,
        status,
    };
    factors(driver, module, pair, &buffers, dir)?;
    // SAFETY: six inputs with the checked G1Carry layout and one independent
    // state per tick. The exchange and status live past graph synchronization.
    let graph = unsafe { pair.build(driver, worlds, &buffers)? };
    unsafe { graph.enqueue(CUstream::null())? };
    driver.synchronize()?;
    check_status(driver, buffers.status)?;
    for (ptr, values) in states.iter().zip(&mut result) {
        driver.copy_d2h(values, *ptr)?;
    }
    drop(graph);
    for ptr in inputs.into_iter().chain(states).chain([exchange, status]) {
        driver.free(ptr)?;
    }
    for (tick, values) in result.iter().enumerate() {
        if let Some(i) = values.iter().position(|v| !v.is_finite()) {
            return Err(format!(
                "non-finite state at tick {}, row {}, column {}",
                tick + 1,
                i / STATE,
                i % STATE
            )
            .into());
        }
    }
    Ok(result)
}

pub(in super::super) fn verify(
    driver: &CudaDriver,
    module: CUmodule,
    data: &Capture,
    dir: &Path,
) -> Result<[Vec<f32>; TICKS]> {
    let result = execute(driver, module, data, dir)?;
    let four = field(dir, "step4", N * 254)?;
    let mut different = 0;
    for (k, values) in result.iter().enumerate() {
        let tick = k + 1;
        let mut stats = [0; 4];
        for (i, x) in values.as_chunks::<STATE>().0.iter().enumerate() {
            let offset = i * 254 + 125 + 4 * k;
            for j in 0..4 {
                stats[j] += usize::from(x[125 + j] != four[offset + j]);
            }
        }
        println!("tick {tick} differing counts for iterations, contacts, rows, limits: {stats:?}");
        different += stats.iter().sum::<usize>();
        let (reference, width) = match tick {
            1 => (&data.one, 242),
            4 => (&four, 254),
            _ => continue,
        };
        for (label, range) in [("q", 0..43), ("v", 43..84), ("warm", 84..125)] {
            let mut norm = ErrorNorm::default();
            for (i, (a, b)) in reference
                .chunks_exact(width)
                .zip(values.as_chunks::<STATE>().0)
                .enumerate()
            {
                norm.add(i, &a[range.clone()], &b[range.clone()]);
            }
            different += norm.changed;
            norm.report(label);
            if norm.changed != 0 {
                let j = range.start + norm.column;
                println!(
                    "reference {:.8e}, native {:.8e}",
                    reference[norm.row * width + j],
                    values[norm.row * STATE + j]
                );
            }
        }
    }
    if different != 0 {
        return Err("forward results differ".into());
    }
    Ok(result)
}
