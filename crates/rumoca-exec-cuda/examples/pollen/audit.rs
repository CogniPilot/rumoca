// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Untimed physics-only diagnostics keep reference commands out of the training loop.

use crate::{Buffers, CudaDriver, Path, PhysicsStages, Result, Trace};
use std::fs;

pub(super) struct Replay<'a> {
    pub oracle: &'a Path,
    pub output: &'a Path,
    pub ticks: usize,
    pub anchor: bool,
}

pub(super) fn run(
    driver: &CudaDriver,
    batch: &Buffers,
    stages: &PhysicsStages<'_>,
    contacts: &super::collision::SelfContact,
    replay: Replay<'_>,
) -> Result<()> {
    let Replay {
        oracle,
        output,
        ticks,
        anchor,
    } = replay;
    let graph = unsafe {
        driver.build_graph_sections(&[
            stages.prefix,
            stages.forces,
            &contacts.stages(),
            stages.integration,
        ])?
    };
    fs::create_dir(output)?;
    for tick in 0..ticks {
        let key = format!("tick{tick:04}");
        let input = oracle.join(&key);
        let trace = Trace(&input);
        let out = output.join(key);
        for (field, ptr, width) in [
            ("ctrl", batch.actuation.control, 15),
            ("dof_damping", batch.actuation.damping, 21),
            ("dof_frictionloss", batch.actuation.dry, 21),
        ] {
            driver.copy_h2d(ptr, &trace.reals(field, width * batch.worlds)?)?;
        }
        let resets = if !anchor && tick > 0 && tick % 4 == 0 {
            Trace(&oracle.join(format!("step{:04}", tick / 4 - 1))).ints("done", batch.worlds)?
        } else {
            vec![0; batch.worlds]
        };
        if anchor || resets.contains(&1) {
            refresh(driver, batch, &trace, anchor, &resets)?;
        }
        unsafe { graph.enqueue(rumoca_exec_cuda::CUstream::null())? };
        driver.synchronize()?;
        dump(driver, batch, contacts, &out)?;
        super::check(driver, batch, &out)?;
    }
    Ok(())
}

fn refresh(
    driver: &CudaDriver,
    b: &Buffers,
    trace: &Trace,
    anchor: bool,
    resets: &[i32],
) -> Result<()> {
    for (field, ptr, width) in [
        ("body_ipos", b.body_ipos, 54),
        ("body_iquat", b.body_iquat, 72),
        ("body_mass", b.body_mass, 18),
        ("body_subtreemass", b.body_subtreemass, 18),
        ("body_inertia", b.body_inertia, 54),
        ("body_invweight0", b.body_invweight0, 36),
        ("dof_armature", b.dof_armature, 21),
        ("dof_invweight0", b.dof_invweight0, 21),
        ("geom_friction", b.geom_friction, 219),
        ("pre_qpos", b.qpos, 22),
        ("pre_qvel", b.velocity, 21),
        ("pre_qacc_warmstart", b.warm, 21),
    ] {
        let values = trace.reals(field, width * b.worlds)?;
        if anchor {
            driver.copy_h2d(ptr, &values)?;
        } else {
            let mut live = crate::read(driver, ptr, values.len())?;
            for ((from, to), _) in values
                .chunks_exact(width)
                .zip(live.chunks_exact_mut(width))
                .zip(resets)
                .filter(|(_, done)| **done == 1)
            {
                to.copy_from_slice(from);
            }
            driver.copy_h2d(ptr, &live)?;
        }
    }
    Ok(())
}

fn dump(
    driver: &CudaDriver,
    b: &Buffers,
    contacts: &super::collision::SelfContact,
    output: &Path,
) -> Result<()> {
    fs::create_dir(output)?;
    for (name, ptr, width) in [
        ("qpos", b.qpos, 22),
        ("qvel", b.velocity, 21),
        ("qacc_warmstart", b.warm, 21),
        ("xpos", b.xpos, 18 * 3),
        ("xquat", b.xquat, 18 * 4),
        ("xanchor", b.xanchor, 16 * 3),
        ("xaxis", b.xaxis, 16 * 3),
        ("geom_xpos", b.geom_pos, 73 * 3),
        ("geom_xquat", b.geom_quat, 73 * 4),
        ("spatial", b.spatial, 21 * 26),
        ("smooth", b.smooth, 219),
        ("contact", b.contacts, 2 * 56),
        ("material", b.material, 2 * 14),
        ("self_found", contacts.found, 1),
        ("self_contacts", contacts.contacts, 4 * 56),
        ("rows", b.rows, b.row_capacity * 28),
        ("advanced", b.advanced, 129 + b.row_capacity),
    ] {
        let mut bytes = vec![0; b.worlds * width * 4];
        driver.copy_bytes_d2h(&mut bytes, ptr)?;
        fs::write(output.join(format!("{name}.bin")), bytes)?;
    }
    Ok(())
}
