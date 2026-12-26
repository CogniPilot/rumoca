// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind both Newton ray products to the generated Newton search output.

use crate::{
    Arg, BLOCK, CUdeviceptr, CUmodule, CUstream, CudaKernelStage, DOFS, GATHER, MASS, ROWS, Result,
    Routing, SPARSE, Source, SparseBuffers, UNWRITTEN, compare, iteration::Ownership,
    warp_abi::contiguous, warp_abi::domain, world_count,
};
use std::{ffi::OsString, path::Path};

const MASS_RAY: &str = "sonic_newton_mass_ray";
const JACOBIAN_RAY: &str = "sonic_newton_jacobian_ray";
const INITIAL_JACOBIAN: &str = "sonic_newton_initial_jacobian";
const INERTIA_SCALE: &str = "sonic_newton_inertia_scale";
const WIDTHS: [usize; 2] = [DOFS, ROWS];

struct Kernel {
    module: CUmodule,
    entry: String,
    lanes: u32,
    arguments: Vec<Arg>,
    output: CUdeviceptr,
}

fn bind_rows(source: &Source<'_>, module: CUmodule, entry: &str, args: &mut [Arg]) -> Result<u32> {
    let lanes = Ownership::Sparse.live_width(source, module, entry, BLOCK, source.row_budget, 0)?;
    // Only the worker domain and step shrink. The capacity and tensor
    // descriptors retain the allocation pitch even for partial warps.
    args[0] = domain(&[world_count(), lanes as usize, 1], 1);
    args[11] = Arg::Unsigned(lanes);
    Ok(lanes)
}

pub(crate) struct Replay {
    candidate: [Kernel; 2],
    reference: Option<[Kernel; 2]>,
    mass: Arg,
    scale: Option<Kernel>,
}

impl Replay {
    pub(crate) fn initial_jacobian(
        &self,
        source: &Source<'_>,
        state: &crate::State,
        products: &crate::setup::Products,
    ) -> Result<crate::iteration::Kernel> {
        let jacobian = &self.candidate[1];
        let mut args = jacobian.arguments.clone();
        let rows = |ptr| contiguous(ptr, 4, &[world_count(), ROWS]);
        args[6] = rows(state.rows.reference);
        args[9] = contiguous(state.acceleration, 4, &[world_count(), DOFS]);
        args[10] = contiguous(products.done, 1, &[world_count()]);
        args[12] = rows(products.residual);
        // Subtracting aref adds one adjoint descriptor to the launch.
        args.push(Arg::Aggregate(Box::new([0; 4])));
        let lanes = bind_rows(source, jacobian.module, INITIAL_JACOBIAN, &mut args)?;
        crate::iteration::Kernel::linear(
            source,
            jacobian.module,
            INITIAL_JACOBIAN,
            lanes,
            BLOCK,
            args,
            &[],
        )
    }

    // The initial Ma product and each subsequent search direction use the
    // same sparse gather. Before skip_empty, even zero-row worlds need Ma.
    pub(crate) fn initial_mass(
        &self,
        source: &Source<'_>,
        state: &crate::State,
        done: CUdeviceptr,
    ) -> Result<crate::iteration::Kernel> {
        let mass = &self.candidate[0];
        let mut arguments = mass.arguments.clone();
        let vector = |ptr| contiguous(ptr, 4, &[world_count(), DOFS]);
        arguments[4] = vector(state.acceleration);
        arguments[5] = contiguous(done, 1, &[world_count()]);
        arguments[6] = vector(state.mass_acceleration);
        Ok(crate::iteration::Kernel::rebind(
            stage(source, mass, &[])?,
            arguments,
        ))
    }

    pub(crate) fn iteration(
        &self,
        source: &Source<'_>,
        direction: CUdeviceptr,
        skip: CUdeviceptr,
    ) -> Result<Vec<crate::iteration::Kernel>> {
        let vector = contiguous(direction, 4, &[world_count(), DOFS]);
        let mask = contiguous(skip, 1, &[world_count()]);
        self.candidate
            .iter()
            .zip([(4, 5), (9, 10)])
            .map(|(kernel, (dir, skipped))| {
                let mut arguments = kernel.arguments.clone();
                arguments[dir] = vector.clone();
                arguments[skipped] = mask.clone();
                Ok(crate::iteration::Kernel::rebind(
                    stage(source, kernel, &[])?,
                    arguments,
                ))
            })
            .collect()
    }

    pub(crate) fn products(&self) -> [CUdeviceptr; 2] {
        self.candidate.each_ref().map(|kernel| kernel.output)
    }

    pub(crate) fn prepare(
        source: &Source<'_>,
        routing: &Routing,
        sparse: &SparseBuffers,
        mass_matrix: CUdeviceptr,
        direction: CUdeviceptr,
        artifact: &Path,
        args: &mut impl Iterator<Item = OsString>,
    ) -> Result<Self> {
        let module = source.device.load_cubin(artifact)?;
        let worlds = world_count();
        let skip: Vec<_> = (0..worlds)
            .map(|world| [u8::from(routing.initially_done(world))])
            .collect();
        let skip = contiguous(source.upload(&skip, 0)?, 1, &[worlds]);
        let vector = contiguous(direction, 4, &[worlds, DOFS]);
        let mass_tensor = contiguous(mass_matrix, 4, &[worlds, MASS]);
        let mass = mass_arguments(source, routing, &mass_tensor, &vector, &skip)?;
        let jacobian = jacobian_arguments(sparse, &vector, &skip);
        let (mass, mass_ref) = prepare_pair(source, module, MASS_RAY, DOFS, mass, vec![], args)?;
        let (mut jacobian, jacobian_ref) = prepare_pair(
            source,
            module,
            JACOBIAN_RAY,
            ROWS,
            jacobian,
            jacobian_options(),
            args,
        )?;
        // Archived packed kernels index their output by physical thread.
        if source.strided_layout(module, "SonicStridedJacobianV1")? {
            jacobian.lanes = bind_rows(source, module, JACOBIAN_RAY, &mut jacobian.arguments)?;
        }
        Ok(Self {
            candidate: [mass, jacobian],
            reference: mass_ref.zip(jacobian_ref).map(|(m, j)| [m, j]),
            mass: mass_tensor,
            scale: None,
        })
    }

    pub(crate) fn prepare_scale(&mut self, source: &Source<'_>) -> Result<CUdeviceptr> {
        let widths = source.words::<4>("mass_rownnz", DOFS)?;
        let offsets = source.words::<4>("mass_rowadr", DOFS)?;
        for (&width, &offset) in widths.iter().zip(&offsets) {
            let width = i32::from_le_bytes(width);
            let offset = i32::from_le_bytes(offset);
            if width <= 0
                || offset < 0
                || offset
                    .checked_add(width)
                    .is_none_or(|end| end > MASS as i32)
            {
                return Err("invalid packed inertia diagonal".into());
            }
        }
        let worlds = world_count();
        let output = source.output(worlds)?;
        self.scale = Some(Kernel {
            module: self.candidate[0].module,
            entry: INERTIA_SCALE.into(),
            lanes: 1,
            arguments: vec![
                domain(&[worlds], 1),
                Arg::Unsigned(DOFS as u32),
                contiguous(source.upload(&widths, 0)?, 4, &[DOFS]),
                contiguous(source.upload(&offsets, 0)?, 4, &[DOFS]),
                self.mass.clone(),
                contiguous(0, 4, &[]),
                contiguous(0, 4, &[]),
                contiguous(output, 4, &[worlds]),
            ],
            output,
        });
        Ok(output)
    }

    pub(crate) fn scale_stage(&self, source: &Source<'_>) -> Result<CudaKernelStage<'_>> {
        stage(
            source,
            self.scale.as_ref().ok_or("missing live inertia scale")?,
            &[],
        )
    }

    pub(crate) fn stages(&self, source: &Source<'_>) -> Result<Vec<CudaKernelStage<'_>>> {
        let mut stages = stages(source, &self.candidate, &[3])?;
        if let Some(scale) = &self.scale {
            stages.push(stage(source, scale, &[])?);
        }
        Ok(stages)
    }

    pub(crate) fn compare(&self, source: &Source<'_>, routing: &Routing) -> Result<usize> {
        let reference = self
            .reference
            .as_ref()
            .ok_or("missing diagnostic ray products")?;
        // Run the pinned kernels in a separate diagnostic graph. The candidate
        // already completed, and its device search vector remains immutable.
        let graph = unsafe {
            source
                .device
                .build_kernel_graph(&stages(source, reference, &[])?)
        }?;
        unsafe { graph.enqueue(CUstream::null()) }?;
        source.device.synchronize()?;
        let compared = self
            .candidate
            .iter()
            .zip(reference)
            .zip(WIDTHS)
            .map(|((candidate, reference), width)| {
                compare_product(source, routing, candidate, reference, width)
            })
            .sum::<Result<usize>>()?;
        if let Some(scale) = &self.scale {
            return Ok(compared + compare(source, "initial_inertia_scale", scale.output, 1, |_| 1)?);
        }
        Ok(compared)
    }
}

fn stages<'a>(
    source: &Source<'_>,
    kernels: &'a [Kernel; 2],
    predecessors: &'a [usize],
) -> Result<Vec<CudaKernelStage<'a>>> {
    kernels
        .iter()
        .map(|kernel| stage(source, kernel, predecessors))
        .collect()
}

fn stage<'a>(
    source: &Source<'_>,
    kernel: &'a Kernel,
    predecessors: &'a [usize],
) -> Result<CudaKernelStage<'a>> {
    Ok(CudaKernelStage {
        function: source.device.get_function(kernel.module, &kernel.entry)?,
        grid: [(crate::worlds() * kernel.lanes).div_ceil(BLOCK), 1, 1],
        block: [BLOCK, 1, 1],
        shared_bytes: 0,
        arguments: &kernel.arguments,
        predecessors,
    })
}

fn mass_arguments(
    source: &Source<'_>,
    routing: &Routing,
    mass: &Arg,
    vector: &Arg,
    skip: &Arg,
) -> Result<Vec<Arg>> {
    let worlds = world_count();
    Ok(vec![
        domain(&[worlds, DOFS], 1),
        contiguous(source.upload_narrow(&routing.mass_starts)?, 4, &[DOFS + 1]),
        contiguous(source.upload(&routing.mass_entries, 0)?, 8, &[GATHER]),
        mass.clone(),
        vector.clone(),
        skip.clone(),
    ])
}

fn jacobian_arguments(sparse: &SparseBuffers, vector: &Arg, skip: &Arg) -> Vec<Arg> {
    let worlds = world_count();
    vec![
        domain(&[worlds, ROWS, 1], 1),
        contiguous(sparse.active_word, 4, &[worlds]),
        contiguous(sparse.width_word, 4, &[worlds, ROWS]),
        contiguous(sparse.start, 4, &[worlds, ROWS]),
        contiguous(sparse.columns_word, 4, &[worlds, 1, SPARSE]),
        contiguous(sparse.jacobian, 4, &[worlds, 1, SPARSE]),
        contiguous(0, 4, &[]),
        contiguous(0, 4, &[]),
        Arg::Unsigned(ROWS as u32),
        vector.clone(),
        skip.clone(),
        Arg::Unsigned(ROWS as u32),
    ]
}

fn jacobian_options() -> Vec<Arg> {
    vec![
        Arg::Unsigned(1),
        Arg::Unsigned(0),
        Arg::Address(0),
        Arg::Aggregate(Box::new([0; 4])),
        Arg::Aggregate(Box::new([0; 4])),
    ]
}

fn prepare_pair(
    source: &Source<'_>,
    module: CUmodule,
    entry: &str,
    width: usize,
    inputs: Vec<Arg>,
    options: Vec<Arg>,
    args: &mut impl Iterator<Item = OsString>,
) -> Result<(Kernel, Option<Kernel>)> {
    let kernel = |module, entry| -> Result<Kernel> {
        let output = source.output(world_count() * width)?;
        let mut arguments = inputs.clone();
        arguments.push(contiguous(output, 4, &[world_count(), width]));
        arguments.extend(options.iter().cloned());
        Ok(Kernel {
            module,
            entry,
            lanes: width as u32,
            arguments,
            output,
        })
    };
    let reference = source.reference(|| {
        let reference = args.next().ok_or("missing pinned Newton ray cubin")?;
        let symbol = args
            .next()
            .ok_or("missing pinned Newton ray entry")?
            .into_string()
            .map_err(|_| "invalid pinned Newton ray entry")?;
        kernel(source.device.load_cubin(Path::new(&reference))?, symbol)
    })?;
    Ok((kernel(module, entry.into())?, reference))
}

fn compare_product(
    source: &Source<'_>,
    routing: &Routing,
    candidate: &Kernel,
    reference: &Kernel,
    width: usize,
) -> Result<usize> {
    let fetch = |address| -> Result<Vec<u8>> {
        let mut bytes = vec![0; world_count() * width * size_of::<f32>()];
        source.device.copy_bytes_d2h(&mut bytes, address)?;
        Ok(bytes)
    };
    let got = fetch(candidate.output)?;
    let want = fetch(reference.output)?;
    let mut count = 0;
    for (index, (&got, &want)) in got
        .as_chunks::<4>()
        .0
        .iter()
        .zip(want.as_chunks::<4>().0)
        .enumerate()
    {
        let world = index / width;
        let cell = index % width;
        let active = routing.rows(world);
        let live = active > 0 && (width == DOFS || cell < active);
        if got != want
            || (live && !f32::from_le_bytes(want).is_finite())
            || (!live && want != UNWRITTEN.to_le_bytes())
        {
            return Err(format!(
                "{} world {world} coordinate {cell}: expected {:08x}, got {:08x}",
                candidate.entry,
                u32::from_le_bytes(want),
                u32::from_le_bytes(got)
            )
            .into());
        }
        count += usize::from(live);
    }
    println!(
        "{}: {count} active values matched pinned Warp bitwise",
        candidate.entry
    );
    Ok(count)
}
