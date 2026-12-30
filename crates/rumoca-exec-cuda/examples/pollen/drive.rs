// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Untimed controller-in-the-loop test. The process boundary accepts only the
//! three motor fields. Neither poses nor reference reactions can enter here.

use crate::{Buffers, CudaDriver, Path, PhysicsStages, Result, Trace};
use std::io::{self, Read, Write};

fn motors(driver: &CudaDriver, batch: &Buffers, input: &mut impl Read) -> Result<()> {
    for (dst, width) in [
        (batch.actuation.control, 15),
        (batch.actuation.dry, 21),
        (batch.actuation.damping, 21),
    ] {
        let mut bytes = vec![0; batch.worlds * width * 4];
        input.read_exact(&mut bytes)?;
        driver.copy_h2d(dst, &Trace::decode("motor", &bytes)?)?;
    }
    Ok(())
}

fn observe(driver: &CudaDriver, batch: &Buffers, output: &mut impl Write) -> Result<()> {
    // qpos, qvel and the force and dry-friction planes consumed by the BAM motor.
    for (ptr, width, first, end) in [
        (batch.qpos, 22, 0, 22),
        (batch.velocity, 21, 0, 21),
        (batch.smooth, 219, 156, 198),
        (batch.advanced, 129 + batch.row_capacity, 42, 78),
        (batch.contacts, 112, 0, 112),
    ] {
        let mut bytes = vec![0; batch.worlds * width * 4];
        driver.copy_bytes_d2h(&mut bytes, ptr)?;
        for row in bytes.chunks_exact(width * 4) {
            output.write_all(&row[first * 4..end * 4])?;
        }
    }
    output.flush()?;
    Ok(())
}

pub(super) fn run(
    driver: &CudaDriver,
    batch: &Buffers,
    stages: &PhysicsStages<'_>,
    contacts: &super::collision::SelfContact,
    steps: usize,
) -> Result<()> {
    let extra = contacts.stages();
    let graph = |tail| unsafe {
        driver.build_graph_sections(&[stages.prefix, stages.forces, &extra, tail])
    };
    let step = graph(stages.integration)?;
    let refresh = graph(stages.forward)?;
    let mut input = io::stdin().lock();
    let mut output = io::stdout().lock();
    writeln!(output, "rumoca-pollen-1 {} 233", batch.worlds)?;
    output.flush()?;
    for _ in 0..steps {
        for tick in 0..4 {
            motors(driver, batch, &mut input)?;
            unsafe { step.enqueue(rumoca_exec_cuda::CUstream::null())? };
            if tick == 3 {
                // Pollen refreshes reactions after each 20 ms control interval.
                unsafe { refresh.enqueue(rumoca_exec_cuda::CUstream::null())? };
            }
            driver.synchronize()?;
            super::check(driver, batch, Path::new("physics"))?;
            observe(driver, batch, &mut output)?;
        }
    }
    Ok(())
}
