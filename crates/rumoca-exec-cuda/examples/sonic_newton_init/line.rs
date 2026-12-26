// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Connect the standalone line search to the live sparse Newton search and ray products.

use crate::{
    Arg, CUdeviceptr, CUmodule, CUstream, CudaGraphStage, CudaKernelStage, DOFS, ROWS, Result,
    Routing, Source, State, UNWRITTEN, ray, search, warp_abi::contiguous, warp_abi::domain,
    world_count, worlds,
};
use std::{ffi::OsString, path::Path};

const LANES: usize = 32;
const COPY_WIDTHS: [usize; 3] = [DOFS, DOFS, ROWS];

pub(crate) struct Inputs<'a> {
    pub(crate) routing: &'a Routing,
    pub(crate) state: &'a State,
    pub(crate) search: &'a search::Replay,
    pub(crate) ray: &'a ray::Replay,
    pub(crate) inertia_scale: CUdeviceptr,
    pub(crate) active: CUdeviceptr,
}

pub(crate) struct Replay {
    candidate: Kernel,
    reference: Option<Kernel>,
    initial: [CUdeviceptr; 3],
    inertia_scale: CUdeviceptr,
}

struct Kernel {
    module: CUmodule,
    entry: String,
    arguments: Vec<Arg>,
    copied: [CUdeviceptr; 3],
    overflow: CUdeviceptr,
    improvement: CUdeviceptr,
    alpha: CUdeviceptr,
    exhausted: CUdeviceptr,
}

impl Replay {
    pub(crate) fn iteration(
        &self,
        source: &Source<'_>,
        buffers: &crate::iteration::Buffers,
    ) -> Result<crate::iteration::Kernel> {
        let mut args = self.candidate.arguments.clone();
        args[23] = world_field(buffers.scale, 0);
        args[24] = world_field(buffers.decrement, 0);
        args[25] = contiguous(buffers.unchanged, 1, &[world_count()]);
        args[26] = world_field(self.candidate.copied[2], ROWS);
        args[27] = world_field(buffers.direction, DOFS);
        args[28] = world_field(buffers.squared, 0);
        args[32] = contiguous(buffers.done, 1, &[world_count()]);
        args[37] = world_field(buffers.overflow, 0);
        crate::iteration::Kernel::bind(
            source,
            self.candidate.module,
            &self.candidate.entry,
            ([worlds(), 1, 1], [LANES as u32, 1, 1], 80),
            args,
            &[0, 1],
        )
    }

    pub(crate) fn convergence_inputs(&self) -> [CUdeviceptr; 6] {
        [
            self.inertia_scale,
            self.candidate.alpha,
            self.candidate.improvement,
            self.candidate.overflow,
            self.candidate.copied[0],
            self.candidate.copied[1],
        ]
    }

    pub(crate) fn gradient_inputs(&self) -> (CUdeviceptr, CUdeviceptr) {
        (self.candidate.alpha, self.candidate.copied[1])
    }

    pub(crate) fn row_inputs(&self) -> (CUdeviceptr, CUdeviceptr) {
        (self.candidate.copied[2], self.candidate.exhausted)
    }

    pub(crate) fn reference_row_inputs(&self) -> Result<(CUdeviceptr, CUdeviceptr)> {
        let kernel = self
            .reference
            .as_ref()
            .ok_or("missing diagnostic line search")?;
        Ok((kernel.copied[2], kernel.exhausted))
    }

    pub(crate) fn prepare(
        source: &Source<'_>,
        inputs: Inputs<'_>,
        artifact: &Path,
        args: &mut impl Iterator<Item = OsString>,
    ) -> Result<Self> {
        let entry = line_entry(
            !crate::resident_limits::config().mjlab_update.is_empty(),
            i64::from_le_bytes(source.words("line_iteration_limit", 1)?[0]),
        )?;
        let arguments = base_arguments(source, &inputs)?;
        let reference = source.reference(|| {
            let reference = args
                .next()
                .ok_or("missing pinned Newton line-search cubin")?;
            let reference_entry = args
                .next()
                .ok_or("missing pinned Newton line-search entry")?
                .into_string()
                .map_err(|_| "invalid pinned Newton line-search entry")?;
            Kernel::new(source, Path::new(&reference), reference_entry, &arguments)
        })?;
        Ok(Self {
            candidate: Kernel::new(source, artifact, entry.into(), &arguments)?,
            reference,
            initial: [
                inputs.state.acceleration,
                inputs.state.mass_acceleration,
                inputs.state.residual,
            ],
            inertia_scale: inputs.inertia_scale,
        })
    }

    pub(crate) fn extend_graph<'a>(
        &'a self,
        source: &Source<'_>,
        stages: &mut Vec<CudaGraphStage<'a>>,
    ) -> Result<()> {
        if stages.len() != 7 {
            return Err("Newton line search expects both rays and the inertia scale".into());
        }
        stages.extend(
            self.candidate
                .stages(source, self.initial, &[4, 5, 6, 7, 8, 9])?,
        );
        Ok(())
    }

    pub(crate) fn compare(&self, source: &Source<'_>, routing: &Routing) -> Result<usize> {
        let reference = self
            .reference
            .as_ref()
            .ok_or("missing diagnostic line search")?;
        let stages = reference.stages(source, self.initial, &[0, 1, 2])?;
        // The diagnostic graph shares immutable inputs with the completed
        // candidate and writes to its own copies of the in/out arrays.
        let graph = unsafe { source.device.build_graph(&stages) }?;
        unsafe { graph.enqueue(CUstream::null()) }?;
        source.device.synchronize()?;
        let [qacc, ma, residual] = self.candidate.copied;
        let [ref_qacc, ref_ma, ref_residual] = reference.copied;
        let fields = [
            ("qacc", qacc, ref_qacc, DOFS),
            ("Ma", ma, ref_ma, DOFS),
            ("Jaref", residual, ref_residual, ROWS),
            ("alpha", self.candidate.alpha, reference.alpha, 1),
            (
                "improvement",
                self.candidate.improvement,
                reference.improvement,
                1,
            ),
        ];
        let mut total = 0;
        let mut bracketed = 0;
        for (name, got, expected, width) in fields {
            let words = read_matching::<4>(source, name, got, expected, world_count() * width)?;
            let (live, brackets) = validate_field(routing, name, width, &words)?;
            total += live;
            bracketed += brackets;
        }
        total += compare_flags(source, &self.candidate, reference)?;
        println!("Newton line search: {total} bitwise values, {bracketed} accepted bracket steps");
        Ok(total)
    }
}

// The loop bound is compiled into the kernel. Distinct entry points also reject
// a stale cubin if the fixture was restaged for a different solver configuration.
fn line_entry(mjlab: bool, iterations: i64) -> Result<&'static str> {
    match (mjlab, iterations) {
        (true, 20) => Ok("sonic_newton_line_search_20"),
        (false, 50) => Ok("sonic_newton_line_search"),
        _ => Err(format!("unexpected line-search limit {iterations} for mjlab={mjlab}").into()),
    }
}

fn validate_field(
    routing: &Routing,
    name: &str,
    width: usize,
    words: &[[u8; 4]],
) -> Result<(usize, usize)> {
    let mut total = 0;
    let mut bracketed = 0;
    for (world, row) in words.chunks_exact(width).enumerate() {
        let live = match routing.rows(world) {
            0 => 0,
            active if width == ROWS => active,
            _ => width,
        };
        if row[..live]
            .iter()
            .any(|&value| !f32::from_le_bytes(value).is_finite())
        {
            return Err(format!("nonfinite line-search {name} in world {world}").into());
        }
        if width == ROWS
            && row[live..]
                .iter()
                .any(|word| *word != UNWRITTEN.to_le_bytes())
        {
            return Err(
                format!("line search wrote inactive Jacobian rows in world {world}").into(),
            );
        }
        if name == "alpha" && live > 0 {
            let alpha = f32::from_le_bytes(row[0]);
            bracketed += usize::from(alpha != 0.0 && alpha != 1.0);
        }
        total += live;
    }
    Ok((total, bracketed))
}

impl Kernel {
    fn new(source: &Source<'_>, path: &Path, entry: String, inputs: &[Arg]) -> Result<Self> {
        let copied = [
            source.output(world_count() * DOFS)?,
            source.output(world_count() * DOFS)?,
            source.output(world_count() * ROWS)?,
        ];
        let overflow = source.upload(&vec![[0; 4]; world_count()], 0)?;
        let exhausted = source.upload(&vec![[0xff]; world_count()], 0)?;
        let improvement = source.output(world_count())?;
        let alpha = source.output(world_count())?;
        let mut arguments = inputs.to_vec();
        arguments.extend([
            world_field(copied[0], DOFS),
            empty(),
            empty(),
            world_field(copied[1], DOFS),
            world_field(overflow, 0),
            world_field(copied[2], ROWS),
            empty(),
            empty(),
            world_field(improvement, 0),
            world_field(alpha, 0),
            contiguous(exhausted, 1, &[world_count()]),
        ]);
        Ok(Self {
            module: source.device.load_cubin(path)?,
            entry,
            arguments,
            copied,
            overflow,
            improvement,
            alpha,
            exhausted,
        })
    }

    fn stages<'a>(
        &'a self,
        source: &Source<'_>,
        initial: [CUdeviceptr; 3],
        predecessors: &'a [usize],
    ) -> Result<[CudaGraphStage<'a>; 4]> {
        let copies = std::array::from_fn::<_, 3, _>(|i| CudaGraphStage::Copy {
            source: initial[i],
            destination: self.copied[i],
            bytes: COPY_WIDTHS[i] * world_count() * size_of::<f32>(),
            predecessors: &[],
        });
        let [qacc, ma, residual] = copies;
        Ok([
            qacc,
            ma,
            residual,
            CudaGraphStage::Kernel(CudaKernelStage {
                function: source.device.get_function(self.module, &self.entry)?,
                grid: [worlds(), 1, 1],
                block: [LANES as u32, 1, 1],
                shared_bytes: 80,
                arguments: &self.arguments,
                predecessors,
            }),
        ])
    }
}

fn empty() -> Arg {
    contiguous(0, 4, &[])
}

fn world_field(address: CUdeviceptr, width: usize) -> Arg {
    if width == 0 {
        contiguous(address, 4, &[world_count()])
    } else {
        contiguous(address, 4, &[world_count(), width])
    }
}

fn float_option(source: &Source<'_>, name: &str) -> Result<Arg> {
    let value = f64::from_le_bytes(source.words::<8>(name, 1)?[0]) as f32;
    if !value.is_finite() || value <= 0.0 {
        return Err(format!("invalid line-search {name}").into());
    }
    Ok(contiguous(
        source.upload(&[value.to_le_bytes()], 0)?,
        4,
        &[1],
    ))
}

fn base_arguments(source: &Source<'_>, inputs: &Inputs<'_>) -> Result<Vec<Arg>> {
    let routing = inputs.routing;
    let done: Vec<_> = (0..world_count())
        .map(|world| [u8::from(routing.initially_done(world))])
        .collect();
    let [mv, jv] = inputs.ray.products();
    Ok(vec![
        domain(&[world_count(), LANES], 1),
        Arg::Unsigned(DOFS as u32),
        float_option(source, "tolerance")?,
        float_option(source, "line_tolerance")?,
        empty(),
        world_field(routing.counts.equalities, 0),
        world_field(routing.counts.frictions, 0),
        world_field(inputs.active, 0),
        world_field(inputs.state.smooth_force, DOFS),
        empty(),
        empty(),
        empty(),
        empty(),
        empty(),
        empty(),
        empty(),
        empty(),
        empty(),
        world_field(inputs.state.rows.diagonal, ROWS),
        world_field(inputs.state.rows.friction, ROWS),
        Arg::Unsigned(ROWS as u32),
        empty(),
        world_field(inputs.inertia_scale, 0),
        world_field(
            source.upload(&vec![1_f32.to_le_bytes(); world_count()], 0)?,
            0,
        ),
        world_field(inputs.search.decrement(), 0),
        empty(),
        world_field(inputs.state.residual, ROWS),
        world_field(inputs.search.direction(), DOFS),
        world_field(inputs.search.squared_direction(), 0),
        world_field(mv, DOFS),
        world_field(jv, ROWS),
        empty(),
        contiguous(source.upload(&done, 0)?, 1, &[world_count()]),
    ])
}

fn read_matching<const WIDTH: usize>(
    source: &Source<'_>,
    name: &str,
    actual: CUdeviceptr,
    expected: CUdeviceptr,
    count: usize,
) -> Result<Vec<[u8; WIDTH]>> {
    let mut actual_bytes = vec![0; count * WIDTH];
    let mut expected_bytes = vec![0; count * WIDTH];
    source.device.copy_bytes_d2h(&mut actual_bytes, actual)?;
    source
        .device
        .copy_bytes_d2h(&mut expected_bytes, expected)?;
    let words = actual_bytes.as_chunks::<WIDTH>().0;
    let expected_words = expected_bytes.as_chunks::<WIDTH>().0;
    if let Some(index) = words.iter().zip(expected_words).position(|(a, b)| a != b) {
        return Err(format!(
            "line-search {name} index {index}: expected {:02x?}, got {:02x?}",
            expected_words[index], words[index]
        )
        .into());
    }
    Ok(words.to_vec())
}

fn compare_flags(source: &Source<'_>, got: &Kernel, expected: &Kernel) -> Result<usize> {
    read_matching::<4>(
        source,
        "overflow",
        got.overflow,
        expected.overflow,
        world_count(),
    )?;
    let exhausted = read_matching::<1>(
        source,
        "exhaustion",
        got.exhausted,
        expected.exhausted,
        world_count(),
    )?;
    Ok(world_count() + exhausted.iter().filter(|&&word| word != [0xff]).count())
}

#[test]
fn line_search_rejects_mixed_solver_settings() -> Result<()> {
    assert_ne!(line_entry(false, 50)?, line_entry(true, 20)?);
    assert!(line_entry(true, 50).is_err());
    assert!(line_entry(false, 20).is_err());
    Ok(())
}
