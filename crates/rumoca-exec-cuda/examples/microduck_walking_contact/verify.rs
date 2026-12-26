// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! The oracle's contact IDs and geometry outputs are read only after execution.

use crate::{BODIES, Buffers, CudaDriver, FEET, GEOMS, JOINTS, Result, Trace, read};

pub(crate) fn same(name: &str, index: usize, expected: &[f32], actual: &[f32]) -> Result<()> {
    if expected.len() != actual.len()
        || expected
            .iter()
            .zip(actual)
            .any(|(a, b)| a.to_bits() != b.to_bits())
    {
        return Err(format!("{name} at {index}: expected {expected:?}, got {actual:?}").into());
    }
    Ok(())
}

#[test]
fn parity_checks_the_sign_bit_and_length() {
    assert!(same("dist", 0, &[0.], &[-0.]).is_err());
    assert!(same("dist", 0, &[0.], &[]).is_err());
    assert!(same("dist", 0, &[0.], &[0.]).is_ok());
}

fn geometry(driver: &CudaDriver, trace: &Trace, batch: &Buffers) -> Result<()> {
    for (key, ptr, count, width) in [
        ("xpos", batch.xpos, BODIES, 3),
        ("xquat", batch.xquat, BODIES, 4),
        ("xanchor", batch.xanchor, JOINTS, 3),
        ("xaxis", batch.xaxis, JOINTS, 3),
    ] {
        let n = batch.samples * count * width;
        let expected = trace.reals(key, n)?;
        let actual = read(driver, ptr, n)?;
        for (index, (a, b)) in expected
            .chunks_exact(width)
            .zip(actual.chunks_exact(width))
            .enumerate()
        {
            same(key, index, a, b)?;
        }
    }
    println!(
        "{} body poses and {} joint frames matched bitwise",
        batch.samples * BODIES,
        batch.samples * JOINTS
    );
    for (key, ptr, plane) in [
        ("geom_xpos", batch.geom_pos, &[0., 0., 0.][..]),
        ("geom_xquat", batch.geom_quat, &[1., 0., 0., 0.][..]),
    ] {
        let n = batch.samples * GEOMS * plane.len();
        let expected = trace.reals(key, n)?;
        let actual = read(driver, ptr, n)?;
        for (index, (a, b)) in expected
            .chunks_exact(plane.len())
            .zip(actual.chunks_exact(plane.len()))
            .enumerate()
        {
            same(key, index, a, b)?;
            if index % GEOMS == 0 {
                same("flat plane", index, plane, b)?;
            }
        }
    }
    println!(
        "{} body-to-geometry transforms matched bitwise",
        batch.samples * GEOMS
    );
    Ok(())
}

struct Reference {
    positions: Vec<f32>,
    distance: Vec<f32>,
    frame: Vec<f32>,
    ids: Vec<i32>,
    dim: Vec<i32>,
    friction: Vec<f32>,
    solref: Vec<f32>,
    solimp: Vec<f32>,
    slots: Vec<Vec<usize>>,
}

fn slots(trace: &Trace, batch: &Buffers, n: usize) -> Result<Vec<Vec<usize>>> {
    let worlds = batch.worlds;
    let counts = trace.ints("nacon", batch.samples / worlds)?;
    let world_ids = trace.ints("contact_worldid", n)?;
    let geoms = trace.ints("contact_geom", 2 * n)?;
    let mut out = vec![Vec::new(); batch.samples * FEET];
    let mut offset = 0;
    for (tick, count) in counts.into_iter().enumerate() {
        let stop = offset + usize::try_from(count)?;
        if stop > n {
            return Err("contact count exceeds trace length".into());
        }
        for index in offset..stop {
            let world = usize::try_from(world_ids[index])?;
            let pair = &geoms[index * 2..index * 2 + 2];
            if world >= worlds || pair[0] != 0 {
                return Err(format!("out-of-profile contact {world} {pair:?}").into());
            }
            let foot = batch
                .soles
                .iter()
                .position(|&sole| sole == pair[1])
                .ok_or("unexpected foot")?;
            out[(tick * worlds + world) * FEET + foot].push(index);
        }
        offset = stop;
    }
    if offset != n || n == 0 {
        return Err("incomplete walking contact trace".into());
    }
    Ok(out)
}

impl Reference {
    fn load(trace: &Trace, batch: &Buffers) -> Result<Self> {
        let distance = trace.floats("contact_dist")?;
        let n = distance.len();
        if trace.ints("contact_type", n)?.iter().any(|&x| x != 1)
            || trace
                .reals("contact_includemargin", n)?
                .iter()
                .any(|&x| x != 0.)
        {
            return Err("expected zero-margin constraint contacts".into());
        }
        Ok(Self {
            positions: trace.reals("contact_pos", 3 * n)?,
            distance,
            frame: trace.reals("contact_frame", 9 * n)?,
            ids: trace.ints("contact_geomcollisionid", n)?,
            dim: trace.ints("contact_dim", n)?,
            friction: trace.reals("contact_friction", 5 * n)?,
            solref: trace.reals("contact_solref", 2 * n)?,
            solimp: trace.reals("contact_solimp", 5 * n)?,
            slots: slots(trace, batch, n)?,
        })
    }

    fn check(&self, lane: usize, actual: &[f32], material: &[f32]) -> Result<()> {
        let indices = &self.slots[lane];
        let n = actual
            .as_chunks::<14>()
            .0
            .iter()
            .take_while(|r| r[4] >= 0.)
            .count();
        if n != indices.len()
            || actual[n * 14..]
                .as_chunks::<14>()
                .0
                .iter()
                .any(|r| r[4] != -1.)
        {
            return Err(format!(
                "lane {lane} expected {} contacts, got {n}: {actual:?}",
                indices.len()
            )
            .into());
        }
        for (&i, row) in indices.iter().zip(actual.as_chunks::<14>().0) {
            same("distance", i, &[self.distance[i]], &row[..1])?;
            same("position", i, &self.positions[i * 3..i * 3 + 3], &row[1..4])?;
            same("collision ID", i, &[self.ids[i] as f32], &row[4..5])?;
            same("frame", i, &self.frame[i * 9..i * 9 + 9], &row[5..14])?;
            same("dimension", i, &[self.dim[i] as f32], &material[..1])?;
            same(
                "friction",
                i,
                &self.friction[i * 5..i * 5 + 5],
                &material[1..6],
            )?;
            same("solref", i, &self.solref[i * 2..i * 2 + 2], &material[6..8])?;
            same(
                "solimp",
                i,
                &self.solimp[i * 5..i * 5 + 5],
                &material[8..13],
            )?;
            same("adhesion", i, &[0.], &material[13..14])?;
        }
        Ok(())
    }
}

pub(crate) fn compare(driver: &CudaDriver, trace: &Trace, batch: &Buffers) -> Result<()> {
    geometry(driver, trace, batch)?;
    let reference = Reference::load(trace, batch)?;
    let lanes = batch.samples * FEET;
    let contacts = read(driver, batch.contacts, lanes * 56)?;
    let material = read(driver, batch.material, lanes * 14)?;
    for (lane, (samples, properties)) in contacts
        .as_chunks::<56>()
        .0
        .iter()
        .zip(material.as_chunks::<14>().0)
        .enumerate()
    {
        reference.check(lane, samples, properties)?;
    }
    let mut histogram = [0; 5];
    for group in &reference.slots {
        histogram[group.len()] += 1;
    }
    println!(
        "{} ordered sole contacts matched bitwise across {lanes} pairs, counts 0..4 {histogram:?}",
        reference.distance.len()
    );
    Ok(())
}
