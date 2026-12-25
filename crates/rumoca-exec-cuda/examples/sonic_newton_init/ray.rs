// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind both Newton ray products to the generated Newton search output.

use super::{
    Arg, BLOCK, CUdeviceptr, CUmodule, CUstream, CudaKernelStage, DOFS, GATHER, MASS, ROWS, Result,
    Routing, SPARSE, Source, SparseBuffers, UNWRITTEN, WORLDS, compare, warp_abi::contiguous,
    warp_abi::domain,
};
use std::{ffi::OsString, path::Path};

const MASS_RAY: &str = "sonic_newton_mass_ray";
const JACOBIAN_RAY: &str = "sonic_newton_jacobian_ray";
const INERTIA_SCALE: &str = "sonic_newton_inertia_scale";
const WIDTHS: [usize; 2] = [DOFS, ROWS];

struct Kernel {
    module: CUmodule,
    entry: String,
    arguments: Vec<Arg>,
    output: CUdeviceptr,
}

pub(super) struct Replay {
    candidate: [Kernel; 2],
    reference: Option<[Kernel; 2]>,
    mass: Arg,
    scale: Option<Kernel>,
}

impl Replay {
    pub(super) fn iteration(
        &self,
        source: &Source<'_>,
        direction: CUdeviceptr,
        skip: CUdeviceptr,
    ) -> Result<Vec<crate::iteration::Kernel>> {
        let vector = contiguous(direction, 4, &[WORLDS as usize, DOFS]);
        let mask = contiguous(skip, 1, &[WORLDS as usize]);
        self.candidate
            .iter()
            .zip(WIDTHS)
            .zip([(4, 5), (9, 10)])
            .map(|((kernel, width), (dir, skipped))| {
                let mut arguments = kernel.arguments.clone();
                arguments[dir] = vector.clone();
                arguments[skipped] = mask.clone();
                Ok(crate::iteration::Kernel::rebind(
                    stage(source, kernel, width, &[])?,
                    arguments,
                ))
            })
            .collect()
    }

    pub(super) fn products(&self) -> [CUdeviceptr; 2] {
        self.candidate.each_ref().map(|kernel| kernel.output)
    }

    pub(super) fn prepare(
        source: &Source<'_>,
        routing: &Routing,
        sparse: &SparseBuffers,
        mass_matrix: CUdeviceptr,
        direction: CUdeviceptr,
        artifact: &Path,
        args: &mut impl Iterator<Item = OsString>,
    ) -> Result<Self> {
        let module = source.device.load_cubin(artifact)?;
        let worlds = WORLDS as usize;
        let skip: Vec<_> = (0..worlds)
            .map(|world| [u8::from(routing.initially_done(world))])
            .collect();
        let skip = contiguous(source.upload(&skip, 0)?, 1, &[worlds]);
        let vector = contiguous(direction, 4, &[worlds, DOFS]);
        let mass_tensor = contiguous(mass_matrix, 4, &[worlds, MASS]);
        let mass = mass_arguments(source, routing, &mass_tensor, &vector, &skip)?;
        let jacobian = jacobian_arguments(sparse, &vector, &skip);
        let (mass, mass_ref) = prepare_pair(source, module, MASS_RAY, DOFS, mass, vec![], args)?;
        let (jacobian, jacobian_ref) = prepare_pair(
            source,
            module,
            JACOBIAN_RAY,
            ROWS,
            jacobian,
            jacobian_options(),
            args,
        )?;
        Ok(Self {
            candidate: [mass, jacobian],
            reference: mass_ref.zip(jacobian_ref).map(|(m, j)| [m, j]),
            mass: mass_tensor,
            scale: None,
        })
    }

    pub(super) fn prepare_scale(&mut self, source: &Source<'_>) -> Result<CUdeviceptr> {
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
        let worlds = WORLDS as usize;
        let output = source.output(worlds)?;
        self.scale = Some(Kernel {
            module: self.candidate[0].module,
            entry: INERTIA_SCALE.into(),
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

    pub(super) fn scale_stage(&self, source: &Source<'_>) -> Result<CudaKernelStage<'_>> {
        stage(
            source,
            self.scale.as_ref().ok_or("missing live inertia scale")?,
            1,
            &[],
        )
    }

    pub(super) fn stages(&self, source: &Source<'_>) -> Result<Vec<CudaKernelStage<'_>>> {
        let mut stages = stages(source, &self.candidate, &[3])?;
        if let Some(scale) = &self.scale {
            stages.push(stage(source, scale, 1, &[])?);
        }
        Ok(stages)
    }

    pub(super) fn compare(&self, source: &Source<'_>, routing: &Routing) -> Result<usize> {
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
        .zip(WIDTHS)
        .map(|(kernel, width)| stage(source, kernel, width, predecessors))
        .collect()
}

fn stage<'a>(
    source: &Source<'_>,
    kernel: &'a Kernel,
    width: usize,
    predecessors: &'a [usize],
) -> Result<CudaKernelStage<'a>> {
    Ok(CudaKernelStage {
        function: source.device.get_function(kernel.module, &kernel.entry)?,
        grid: [(WORLDS * width as u32).div_ceil(BLOCK), 1, 1],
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
    let worlds = WORLDS as usize;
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
    let worlds = WORLDS as usize;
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
        let output = source.output(WORLDS as usize * width)?;
        let mut arguments = inputs.clone();
        arguments.push(contiguous(output, 4, &[WORLDS as usize, width]));
        arguments.extend(options.iter().cloned());
        Ok(Kernel {
            module,
            entry,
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
        let mut bytes = vec![0; WORLDS as usize * width * size_of::<f32>()];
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
