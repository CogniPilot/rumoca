// SPDX-License-Identifier: Apache-2.0
// Sparse Newton setup follows MuJoCo Warp 4.1.0, solver.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.

//! Launch descriptors shared between the live graph and the mixed-world check.

use crate::{
    BLOCK, CUdeviceptr, CUmodule, CUstream, DOFS, Result, Source, WORD, gradient_cells,
    iteration::Kernel,
    warp_abi::{contiguous, domain},
    world_count, worlds,
};

pub(crate) struct Fields {
    pub(crate) rows: CUdeviceptr,
    pub(crate) alpha: CUdeviceptr,
    pub(crate) prior: CUdeviceptr,
    pub(crate) smooth: CUdeviceptr,
    pub(crate) acceleration: CUdeviceptr,
    pub(crate) constraint: CUdeviceptr,
    pub(crate) iterations: CUdeviceptr,
    pub(crate) search_dot: CUdeviceptr,
    pub(crate) done: CUdeviceptr,
    pub(crate) remaining: CUdeviceptr,
    pub(crate) norm: CUdeviceptr,
    pub(crate) decrement: CUdeviceptr,
    pub(crate) scale: CUdeviceptr,
    pub(crate) unchanged: CUdeviceptr,
}

struct Entries<'a> {
    dof: (CUmodule, &'a str),
    solver: (CUmodule, &'a str),
    skip: (CUmodule, &'a str),
    gradient: (CUmodule, &'a str),
}

impl Fields {
    // The seed, grouped rank updates and initial Cholesky must all observe
    // the same live done mask after skip_empty, even across episode resets.
    pub(crate) fn matrix_kernels(
        &self,
        seed: crate::CudaKernelStage<'_>,
        groups: crate::CudaKernelStage<'_>,
        search: crate::CudaKernelStage<'_>,
    ) -> [Kernel; 3] {
        [(seed, 9), (groups, 16), (search, 2)].map(|(launch, slot)| {
            let mut args = launch.arguments.to_vec();
            args[slot] = contiguous(self.done, 1, &[world_count()]);
            Kernel::rebind(
                crate::CudaKernelStage {
                    predecessors: &[],
                    ..launch
                },
                args,
            )
        })
    }

    pub(crate) fn kernels(&self, source: &Source<'_>) -> Result<[Kernel; 4]> {
        let module = source
            .device
            .load_cubin(&source.root.join("newton_setup.cubin"))?;
        self.bind(
            source,
            Entries {
                dof: (module, "sonic_newton_warm_start"),
                solver: (module, "sonic_newton_initialize_solver"),
                skip: (module, "sonic_newton_skip_empty"),
                gradient: (module, "sonic_newton_initialize_gradient"),
            },
        )
    }

    fn bind(&self, source: &Source<'_>, entries: Entries<'_>) -> Result<[Kernel; 4]> {
        let count = world_count();
        let vector = |address| contiguous(address, WORD, &[count, DOFS]);
        let world = |address| contiguous(address, WORD, &[count]);
        let mask = |address| contiguous(address, 1, &[count]);
        let bind = |(module, entry), width, arguments| {
            Kernel::linear(source, module, entry, width, BLOCK, arguments, &[])
        };
        Ok([
            bind(
                entries.dof,
                DOFS as u32,
                vec![
                    domain(&[count, DOFS], 1),
                    world(self.rows),
                    vector(self.prior),
                    vector(self.smooth),
                    vector(self.acceleration),
                    vector(self.constraint),
                ],
            )?,
            bind(
                entries.solver,
                1,
                vec![
                    domain(&[count], 1),
                    world(self.iterations),
                    world(self.search_dot),
                    mask(self.done),
                ],
            )?,
            bind(
                entries.skip,
                1,
                vec![
                    domain(&[count], 1),
                    world(self.rows),
                    mask(self.done),
                    contiguous(self.remaining, WORD, &[1]),
                ],
            )?,
            bind(
                entries.gradient,
                1,
                vec![
                    domain(&[count], 1),
                    world(self.rows),
                    world(self.alpha),
                    mask(self.done),
                    world(self.norm),
                    world(self.decrement),
                    world(self.scale),
                    mask(self.unchanged),
                ],
            )?,
        ])
    }
}

fn reference(source: &Source<'_>, fields: &Fields) -> Result<[Kernel; 4]> {
    let load = |file| source.device.load_cubin(&source.root.join(file));
    let solver = load("warp_solver.cubin")?;
    fields.bind(
        source,
        Entries {
            dof: (
                load("warp_warm_start.cubin")?,
                "_solve_init_dof__locals__kernel_dc58a153_cuda_kernel_forward",
            ),
            solver: (solver, "_solve_init_efc_332d2fcc_cuda_kernel_forward"),
            skip: (solver, "_solve_skip_empty_efc_c41bbb12_cuda_kernel_forward"),
            gradient: (
                load("warp_initialize_gradient.cubin")?,
                "_update_gradient_zero_grad_dot__locals__kernel_339ded4a_cuda_kernel_forward",
            ),
        },
    )
}

fn probe(source: &Source<'_>, pinned: bool) -> Result<Vec<u8>> {
    let count = world_count();
    let rows: Vec<_> = (0..worlds()).map(|i| (i % 3).to_le_bytes()).collect();
    let vector = |sign: f32| {
        let values: Vec<_> = (0..gradient_cells())
            .map(|i| (sign * (i + 1) as f32).to_le_bytes())
            .collect();
        source.upload(&values, 0)
    };
    let fields = Fields {
        rows: source.upload(&rows, 0)?,
        alpha: source.output(count)?,
        prior: vector(1.0)?,
        smooth: vector(-1.0)?,
        acceleration: source.output(gradient_cells())?,
        constraint: source.output(gradient_cells())?,
        iterations: source.output(count)?,
        search_dot: source.output(count)?,
        done: source.upload(&vec![[1_u8]; count], 0)?,
        remaining: source.upload(&[worlds().to_le_bytes()], 0)?,
        norm: source.output(count)?,
        decrement: source.output(count)?,
        scale: source.output(count)?,
        unchanged: source.upload(&vec![[0xff_u8]; count], 0)?,
    };
    let [warm, reset, skip, gradient] = if pinned {
        reference(source, &fields)?
    } else {
        fields.kernels(source)?
    };
    // Replaying skip must leave previously retired worlds alone. Unwritten
    // outputs on either side of the mask keep their original sentinel bits.
    let stages = [&warm, &reset, &skip, &skip, &gradient].map(|k| [k.stage()]);
    let sections = stages.each_ref().map(|s| s.as_slice());
    let graph = unsafe { source.device.build_graph_sections(&sections) }?;
    unsafe { graph.enqueue(CUstream::null()) }?;
    source.device.synchronize()?;
    let mut bytes = Vec::new();
    for (ptr, size) in [
        (fields.acceleration, gradient_cells() * WORD),
        (fields.constraint, gradient_cells() * WORD),
        (fields.iterations, count * WORD),
        (fields.search_dot, count * WORD),
        (fields.done, count),
        (fields.norm, count * WORD),
        (fields.decrement, count * WORD),
        (fields.scale, count * WORD),
        (fields.unchanged, count),
        (fields.remaining, WORD),
    ] {
        let offset = bytes.len();
        bytes.resize(offset + size, 0);
        source.device.copy_bytes_d2h(&mut bytes[offset..], ptr)?;
    }
    let expected = worlds() - worlds().div_ceil(3);
    if !bytes.ends_with(&expected.to_le_bytes()) {
        return Err("Newton initialization retired the wrong number of worlds".into());
    }
    Ok(bytes)
}

pub(crate) fn compare(source: &Source<'_>) -> Result<()> {
    let actual = probe(source, false)?;
    let expected = probe(source, true)?;
    if let Some(offset) = actual.iter().zip(expected).position(|(&a, b)| a != b) {
        return Err(format!("Newton setup differs from Warp at byte {offset}").into());
    }
    println!(
        "Newton setup: {} matching bytes across {} mixed worlds",
        actual.len(),
        worlds()
    );
    Ok(())
}
