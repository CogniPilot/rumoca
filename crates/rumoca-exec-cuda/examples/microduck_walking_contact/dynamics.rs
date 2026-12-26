// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind domain-randomized physical parameters to the compact MicroDuck tree.

use crate::{Arg, BODIES, Buffers, CudaDriver, Result, Trace, read, real, verify::same};
use Arg::{Address, Unsigned};

pub(crate) fn spatial(batch: &Buffers, driver: &CudaDriver, trace: &Trace) -> Result<Vec<Arg>> {
    let n = batch.samples * BODIES;
    let input = |name, width| real(driver, &trace.reals(name, n * width)?);
    if trace.ints("body_parentid", BODIES)?
        != [0, 0, 0, 2, 3, 4, 5, 6, 2, 8, 9, 10, 11, 2, 13, 14, 15, 16]
    {
        return Err("unexpected walking body order".into());
    }
    Ok(vec![
        Address(batch.xpos),
        Address(batch.xquat),
        Address(batch.xanchor),
        Address(batch.xaxis),
        Address(input("body_ipos", 3)?),
        Address(input("body_iquat", 4)?),
        Address(input("body_mass", 1)?),
        Address(input("body_subtreemass", 1)?),
        Address(input("body_inertia", 3)?),
        Address(batch.spatial),
        Address(batch.status),
        Address(batch.cursor),
        Unsigned(batch.worlds as u32),
    ])
}

pub(crate) fn smooth(batch: &Buffers, driver: &CudaDriver, trace: &Trace) -> Result<Vec<Arg>> {
    let n = batch.samples;
    let input = |name, count| real(driver, &trace.reals(name, count)?);
    let joints = trace.ints("actuator_trnid", 30)?;
    if joints
        .as_chunks::<2>()
        .0
        .iter()
        .enumerate()
        .any(|(i, &j)| j != [1 + i as i32, -1])
    {
        return Err("unexpected actuator transmission".into());
    }
    if trace
        .reals("xfrc_applied", n * BODIES * 6)?
        .iter()
        .any(|&x| x != 0.)
    {
        return Err("external body wrench in walking profile".into());
    }
    Ok(vec![
        Address(batch.spatial),
        Address(batch.velocity),
        Address(input("dof_armature", n * 21)?),
        Address(batch.actuation.damping),
        Address(input("gravity", 3)?),
        Address(batch.actuation.control),
        Address(input("actuator_ctrlrange", 30)?),
        Address(input("actuator_forcerange", 30)?),
        Address(input("qfrc_applied", n * 21)?),
        Address(batch.smooth),
        Address(batch.status),
        Address(batch.cursor),
        Unsigned(batch.worlds as u32),
    ])
}

pub(crate) fn compare(batch: &Buffers, driver: &CudaDriver, trace: &Trace) -> Result<()> {
    let n = batch.samples;
    let spatial = read(driver, batch.spatial, n * 21 * 26)?;
    for (key, width, offset) in [
        ("xipos", 3, 6),
        ("xiquat", 4, 9),
        ("subtree_com", 3, 13),
        ("cinert", 10, 16),
        ("cdof", 6, 0),
    ] {
        let count = if key == "cdof" { 21 } else { BODIES };
        let first = usize::from(count == BODIES);
        let expected = trace.reals(key, n * count * width)?;
        for index in 0..n * count {
            if index % count < first {
                continue;
            }
            let pos = ((index / count) * 21 + index % count - first) * 26 + offset;
            same(
                key,
                index,
                &expected[index * width..index * width + width],
                &spatial[pos..pos + width],
            )?;
        }
    }
    println!(
        "{} spatial motion axes and {} body inertias matched bitwise",
        n * 21,
        n * 17
    );
    drop(spatial);
    let smooth = read(driver, batch.smooth, n * 219)?;
    for (key, width, offset) in [
        ("M", 156, 0),
        ("qfrc_bias", 21, 156),
        ("qfrc_actuator", 21, 177),
        ("qfrc_smooth", 21, 198),
    ] {
        let expected = trace.reals(key, n * width)?;
        for (index, &value) in expected.iter().enumerate() {
            let pos = (index / width) * 219 + offset + index % width;
            same(key, index, &[value], &smooth[pos..pos + 1])?;
        }
    }
    println!(
        "{} packed mass and smooth-force values matched bitwise",
        n * 219
    );
    Ok(())
}

pub(crate) fn rows(batch: &Buffers, driver: &CudaDriver, trace: &Trace) -> Result<Vec<Arg>> {
    let n = batch.samples;
    let input = |name, count| real(driver, &trace.reals(name, count)?);
    if batch.soles != [30, 69] {
        return Err("unexpected sole order".into());
    }
    Ok(vec![
        Address(batch.spatial),
        Address(batch.qpos),
        Address(batch.velocity),
        Address(batch.contacts),
        Address(batch.material),
        Address(input("body_invweight0", n * BODIES * 2)?),
        Address(batch.actuation.dry),
        Address(input("dof_invweight0", n * 21)?),
        Address(input("dof_solref", 21 * 2)?),
        Address(input("dof_solimp", 21 * 5)?),
        Address(input("jnt_solref", 16 * 2)?),
        Address(input("jnt_solimp", 16 * 5)?),
        Address(input("jnt_range", 16 * 2)?),
        Address(input("jnt_margin", 16)?),
        Address(input("impratio_invsqrt", 1)?),
        Address(input("timestep", 1)?),
        Address(batch.rows),
        Address(batch.status),
        Address(batch.cursor),
        Unsigned(batch.worlds as u32),
    ])
}

const ROWS: usize = 64;
const STRIDE: usize = 28;

fn active_rows(start: usize, counts: &[i32], rows: &[f32]) -> Result<Vec<usize>> {
    let mut active = Vec::new();
    for (index, &count) in counts.iter().enumerate() {
        let first = index * ROWS;
        let count = usize::try_from(count)?;
        let group = &rows[first * STRIDE..(first + ROWS) * STRIDE];
        let actual = group
            .as_chunks::<STRIDE>()
            .0
            .iter()
            .take_while(|r| r[26] > 0.)
            .count();
        if count != actual
            || group[actual * STRIDE..]
                .as_chunks::<STRIDE>()
                .0
                .iter()
                .any(|r| r[26] != 0.)
        {
            let index = start + index;
            return Err(
                format!("sample {index} expected {count} active rows, got {actual}").into(),
            );
        }
        active.extend(first..first + count);
    }
    Ok(active)
}

#[test]
fn window_rows_use_local_offsets_and_global_sample_ids() {
    let mut rows = vec![0.0; 2 * ROWS * STRIDE];
    rows[26] = 1.0;
    rows[ROWS * STRIDE + 26] = 2.0;
    assert_eq!(active_rows(4096, &[1, 1], &rows).unwrap(), [0, ROWS]);
    rows[(ROWS + 2) * STRIDE + 26] = 3.0;
    let err = active_rows(4096, &[1, 1], &rows).unwrap_err();
    assert!(err.to_string().contains("sample 4097"));
}

pub(crate) fn compare_rows(batch: &Buffers, driver: &CudaDriver, trace: &Trace) -> Result<()> {
    // At 8192 worlds the Jacobian and native table each exceed 1 GiB.
    // Read matching windows after the run, keeping absolute diagnostic indices.
    const WINDOW: usize = 4096;
    let counts = trace.ints("nefc", batch.samples)?;
    let mut total = 0;
    for (chunk, counts) in counts.chunks(WINDOW).enumerate() {
        let start = chunk * WINDOW;
        let first = start * ROWS;
        let end = first + counts.len() * ROWS;
        let address = batch.rows + (first * STRIDE * size_of::<f32>()) as u64;
        let rows = read(driver, address, (end - first) * STRIDE)?;
        let active = active_rows(start, counts, &rows)?;
        total += active.len();
        for (key, width, offset) in [
            ("efc_J", 24, 0),
            ("efc_vel", 1, 24),
            ("efc_aref", 1, 25),
            ("efc_D", 1, 26),
            ("efc_frictionloss", 1, 27),
        ] {
            let expected = trace.real_range(
                key,
                batch.samples * ROWS * width,
                first * width..end * width,
            )?;
            for &index in &active {
                let pos = index * STRIDE + offset;
                same(
                    key,
                    first + index,
                    &expected[index * width..index * width + width],
                    &rows[pos..pos + width],
                )?;
            }
        }
    }
    println!("{total} dense friction, limit and pyramidal contact rows matched bitwise");
    Ok(())
}
