//! Exercise every factorization status on the pinned CUDA deployment.

use super::{
    Buffers, CUstream, CudaDriver, DOFS, FACTOR_CELLS, OUTPUTS, PIVOT_WORLDS as WORLDS, Path,
    Publisher, Result, SEED, WORD, check_factors,
};
use crate::MASS_ENTRIES;

const PIVOT_VALUES: [f32; 10] = [
    1.0,
    0.0,
    -0.0,
    -1.0,
    f32::NAN,
    f32::INFINITY,
    f32::NEG_INFINITY,
    f32::from_bits(1),
    f32::from_bits(0x7fa0_0001),
    f32::from_bits(0xffc0_0001),
];
const SOLVE_INPUTS: [(&str, &str); 2] = [
    ("M", "qfrc_smooth"),
    ("damped_mass", "constraint_mass_acceleration"),
];

fn diagonal_offsets(archive: &Path) -> Result<[usize; DOFS]> {
    let gather = std::fs::read(archive.join("inertia_gather.bin"))?;
    let (words, remaining) = gather.as_chunks::<WORD>();
    if !remaining.is_empty() || words.len() != FACTOR_CELLS {
        return Err("unexpected inertia gather layout for pivot cases".into());
    }
    let diagonal =
        std::array::from_fn(|index| u32::from_le_bytes(words[index * (DOFS + 1)]) as usize);
    let mut offsets = diagonal;
    offsets.sort_unstable();
    if offsets[DOFS - 1] >= MASS_ENTRIES || offsets.windows(2).any(|pair| pair[0] == pair[1]) {
        return Err("invalid packed diagonal in inertia gather layout".into());
    }
    Ok(diagonal)
}

fn matrix_cases(
    offsets: &[usize; DOFS],
    solve: usize,
    multiple: bool,
) -> (Vec<u8>, [usize; WORLDS]) {
    let mut mass = vec![0; MASS_ENTRIES * WORLDS * WORD];
    let mut expected = [0; WORLDS];
    for (world, (row, expected)) in mass
        .as_chunks_mut::<{ MASS_ENTRIES * WORD }>()
        .0
        .iter_mut()
        .zip(&mut expected)
        .enumerate()
    {
        let case = solve * WORLDS + world;
        let pivot = case / PIVOT_VALUES.len();
        let secondary = (pivot + 9) % DOFS;
        let (words, _) = row.as_chunks_mut::<WORD>();
        for (index, &packed) in offsets.iter().enumerate() {
            let value = if index == pivot {
                PIVOT_VALUES[case % PIVOT_VALUES.len()]
            } else if multiple && pivot < DOFS && index == secondary {
                -1.0
            } else {
                1.0
            };
            if *expected == 0 && value.partial_cmp(&0.0) != Some(std::cmp::Ordering::Greater) {
                *expected = index + 1;
            }
            words[packed] = value.to_le_bytes();
        }
    }
    (mass, expected)
}

fn check_status(
    factors: &[u8],
    expected: &[usize; WORLDS],
    mode: &str,
    solve: usize,
) -> Result<()> {
    for (world, (row, &expected)) in factors
        .as_chunks::<{ (FACTOR_CELLS + 1) * WORD }>()
        .0
        .iter()
        .zip(expected)
        .enumerate()
    {
        let (words, _) = row.as_chunks::<WORD>();
        let actual = f32::from_le_bytes(words[FACTOR_CELLS]);
        if actual.to_bits() != (expected as f32).to_bits() {
            return Err(format!(
                "{mode}, solve {solve}, world {world}: expected first failed pivot {expected}, got {actual}"
            ).into());
        }
    }
    Ok(())
}

fn compare_outputs(
    driver: &CudaDriver,
    data: [&Buffers; 2],
    publishers: &[Publisher<'_>; 2],
    expected: &[[usize; WORLDS]; 2],
    mode: &str,
) -> Result<()> {
    let columns = FACTOR_CELLS + 1;
    let mut factors = [
        vec![0; columns * WORLDS * WORD],
        vec![0; columns * WORLDS * WORD],
    ];
    let mut acceleration = [vec![0; DOFS * WORLDS * WORD], vec![0; DOFS * WORLDS * WORD]];
    for (solve, &(output, _)) in OUTPUTS.iter().enumerate() {
        for (engine, publisher) in publishers.iter().enumerate() {
            driver.copy_bytes_d2h(&mut factors[engine], publisher.factors[solve].data)?;
            driver.copy_bytes_d2h(&mut acceleration[engine], data[engine][output])?;
            check_status(&factors[engine], &expected[solve], mode, solve)
                .map_err(|error| format!("{} {error}", ["Warp", "Rumoca"][engine]))?;
        }
        check_factors(&factors[0], &factors[1], columns, 0, solve)
            .map_err(|error| format!("{mode}: {error}"))?;
        if acceleration[0] != acceleration[1] {
            return Err(format!("{mode}, solve {solve}: inertia acceleration bits differ").into());
        }
    }
    Ok(())
}

pub(super) fn compare(
    driver: &CudaDriver,
    stream: CUstream,
    archive: &Path,
    publishers: &[Publisher<'_>; 2],
    data: [&Buffers; 2],
) -> Result<()> {
    let offsets = diagonal_offsets(archive)?;
    let rhs = 1.0f32.to_le_bytes().repeat(WORLDS * DOFS);
    for &(_, rhs_field) in &SOLVE_INPUTS {
        driver.copy_bytes_h2d(data[0][rhs_field], &rhs)?;
    }
    let seed = SEED.map(|value| vec![value; rhs.len()]);
    for (multiple, mode) in [(false, "single-pivot"), (true, "two-pivot")] {
        let mut expected = [[0; WORLDS]; 2];
        for (solve, &(mass_field, _)) in SOLVE_INPUTS.iter().enumerate() {
            let (mass, status) = matrix_cases(&offsets, solve, multiple);
            driver.copy_bytes_h2d(data[0][mass_field], &mass)?;
            expected[solve] = status;
        }
        for (engine, publisher) in publishers.iter().enumerate() {
            for &(output, _) in OUTPUTS {
                driver.copy_bytes_h2d(data[engine][output], &seed[engine])?;
            }
            publisher.launch(driver, stream)?;
        }
        compare_outputs(driver, data, publishers, &expected, mode)?;
        println!(
            "Matched first failed pivot, factors, and acceleration in {} {mode} cases",
            WORLDS * SOLVE_INPUTS.len()
        );
    }
    Ok(())
}
