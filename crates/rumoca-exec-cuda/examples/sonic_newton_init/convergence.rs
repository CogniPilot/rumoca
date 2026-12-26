// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Check the first Newton iteration boundary with the live solver state.

mod recovery_probe;

use crate::{
    Arg, BLOCK, CUdeviceptr, CUmodule, CUstream, CudaGraphStage, CudaKernelStage, DOFS, Result,
    Routing, Source, gradient_cells, gradient_update, line, search,
    warp_abi::{contiguous, domain},
    world_count,
};
use std::{ffi::OsString, path::Path};

const ITERATIONS_OVERFLOW: i32 = 1 << 9;
pub(crate) const ITERATION_FLAGS: i32 = ITERATIONS_OVERFLOW | (1 << 10);

pub(crate) struct Inputs<'a> {
    pub(crate) routing: &'a Routing,
    pub(crate) active: CUdeviceptr,
    pub(crate) smooth_force: CUdeviceptr,
    pub(crate) line: &'a line::Replay,
    pub(crate) gradient: &'a gradient_update::Replay,
    pub(crate) search: &'a search::NextReplay,
}

pub(crate) struct Replay {
    candidate: Batch,
    reference: Option<Batch>,
    acceleration: CUdeviceptr,
    overflow: CUdeviceptr,
    options: Options,
}

struct Options {
    stop: Vec<Arg>,
    recovery: Vec<Arg>,
    initially_done: Vec<[u8; 1]>,
    limit: u32,
}

struct Entry {
    module: CUmodule,
    symbol: String,
    args: Vec<Arg>,
}

struct Batch {
    stop: Entry,
    recover: Entry,
    done: CUdeviceptr,
    niter: CUdeviceptr,
    overflow: CUdeviceptr,
    remaining: CUdeviceptr,
    force: CUdeviceptr,
}

impl Replay {
    pub(crate) fn live_status(&self) -> [CUdeviceptr; 3] {
        [
            self.candidate.done,
            self.candidate.overflow,
            self.candidate.niter,
        ]
    }

    pub(crate) fn remaining(&self, source: &Source<'_>) -> Result<u32> {
        let count = read::<4>(source, self.candidate.remaining, 1)?;
        Ok(u32::from_le_bytes(count[0]))
    }

    pub(crate) fn iteration(
        &self,
        source: &Source<'_>,
        predecessors: &[usize],
    ) -> Result<crate::iteration::Kernel> {
        let CudaGraphStage::Kernel(stage) =
            self.candidate
                .stop
                .stage(source, world_count(), predecessors)?
        else {
            return Err("invalid Newton convergence launch layout".into());
        };
        Ok(crate::iteration::Kernel::rebind(
            stage,
            self.candidate.stop.args.clone(),
        ))
    }

    pub(crate) fn remaining_address(&self) -> CUdeviceptr {
        self.candidate.remaining
    }

    pub(crate) fn loop_arguments(
        &self,
        iterations: CUdeviceptr,
        advance: bool,
        include_first: bool,
    ) -> [Arg; 4] {
        // The watchdog starts at one for the isolated first-iteration check.
        // The solver's per-world limit is unchanged when starting at iteration zero.
        [
            Arg::Address(self.candidate.remaining),
            Arg::Address(iterations),
            Arg::Unsigned(self.options.limit + u32::from(include_first)),
            Arg::Boolean(advance),
        ]
    }

    pub(crate) fn loop_control<'a>(
        &self,
        source: &Source<'_>,
        arguments: &'a [Arg],
    ) -> Result<CudaKernelStage<'a>> {
        Ok(CudaKernelStage {
            function: source
                .device
                .get_function(self.candidate.stop.module, "sonic_newton_continue")?,
            grid: [1, 1, 1],
            block: [1, 1, 1],
            shared_bytes: 0,
            arguments,
            predecessors: &[],
        })
    }

    pub(crate) fn final_force(
        &self,
        source: &Source<'_>,
    ) -> Result<(CudaKernelStage<'_>, CUdeviceptr)> {
        let CudaGraphStage::Kernel(stage) =
            self.candidate
                .recover
                .stage(source, gradient_cells(), &[])?
        else {
            return Err("invalid Newton force recovery launch layout".into());
        };
        Ok((stage, self.candidate.force))
    }

    pub(crate) fn prepare(
        source: &Source<'_>,
        inputs: Inputs<'_>,
        artifact: &Path,
        args: &mut impl Iterator<Item = OsString>,
    ) -> Result<Self> {
        let options = Options::prepare(source, &inputs)?;
        let reference = source.reference(|| {
            let done_module = args.next().ok_or("missing pinned convergence artifact")?;
            let done_symbol = next_symbol(args)?;
            let recovery_module = args.next().ok_or("missing pinned recovery artifact")?;
            let recovery_symbol = next_symbol(args)?;
            Batch::new(
                source,
                &options,
                (
                    source.device.load_cubin(Path::new(&done_module))?,
                    done_symbol,
                ),
                (
                    source.device.load_cubin(Path::new(&recovery_module))?,
                    recovery_symbol,
                ),
                None,
            )
        })?;
        let [_, _, _, overflow, acceleration, _] = inputs.line.convergence_inputs();
        let module = source.device.load_cubin(artifact)?;
        Ok(Self {
            candidate: Batch::new(
                source,
                &options,
                (module, "sonic_newton_check_convergence".into()),
                (module, "sonic_newton_recover_force".into()),
                None,
            )?,
            reference,
            acceleration,
            overflow,
            options,
        })
    }

    pub(crate) fn run(&self, source: &Source<'_>) -> Result<()> {
        self.candidate.run(source, self.overflow)
    }

    pub(crate) fn compare(&self, source: &Source<'_>) -> Result<usize> {
        let reference = self
            .reference
            .as_ref()
            .ok_or("missing diagnostic convergence")?;
        reference.run(source, self.overflow)?;
        let mut total = 0;
        let done = exact::<1>(
            source,
            "done",
            self.candidate.done,
            reference.done,
            world_count(),
        )?;
        if done != source.words::<1>("post_line_done", world_count())? {
            return Err("live convergence mask differs from the captured first iteration".into());
        }
        total += world_count();
        for (name, actual, expected) in [
            ("post_line_niter", self.candidate.niter, reference.niter),
            (
                "post_line_overflow",
                self.candidate.overflow,
                reference.overflow,
            ),
        ] {
            let values = exact::<4>(source, name, actual, expected, world_count())?;
            let mask = if name == "post_line_overflow" {
                ITERATION_FLAGS
            } else {
                -1
            };
            let archive = source.words::<4>(name, world_count())?;
            if values
                .iter()
                .zip(archive)
                .any(|(&a, b)| i32::from_le_bytes(a) != (i32::from_le_bytes(b) & mask))
            {
                return Err(
                    format!("live {name} differs from the captured first iteration").into(),
                );
            }
            total += world_count();
        }
        let remaining = exact::<4>(
            source,
            "remaining",
            self.candidate.remaining,
            reference.remaining,
            1,
        )?;
        let unfinished = done.iter().filter(|&&flag| flag == [0]).count();
        if u32::from_le_bytes(remaining[0]) as usize != unfinished {
            return Err("Newton remaining count disagrees with the done mask".into());
        }
        total += 1;
        let force = exact::<4>(
            source,
            "recovered force",
            self.candidate.force,
            reference.force,
            world_count() * DOFS,
        )?;
        total += force.len();
        let acceleration = read::<4>(source, self.acceleration, world_count() * DOFS)?;
        let force = check_completed(source, "qfrc_constraint", &done, &force)?;
        let acceleration = check_completed(source, "qacc", &done, &acceleration)?;
        println!(
            "Newton convergence: {total} bitwise values, {} finished, {unfinished} continuing",
            world_count() - unfinished
        );
        println!(
            "Newton first-iteration final state: {force} force and {acceleration} acceleration values matched"
        );
        recovery_probe::compare(source, &self.candidate.recover, &reference.recover)?;
        Ok(total
            + force
            + acceleration
            + self.compare_limit(source, &done, unfinished, reference)?)
    }

    fn compare_limit(
        &self,
        source: &Source<'_>,
        done: &[[u8; 1]],
        unfinished: usize,
        oracle: &Batch,
    ) -> Result<usize> {
        let Some(world) = done.iter().position(|&flag| flag == [0]) else {
            return Ok(0);
        };
        let candidate = self
            .candidate
            .with_limit_probe(source, &self.options, world)?;
        let reference = oracle.with_limit_probe(source, &self.options, world)?;
        candidate.run(source, self.overflow)?;
        reference.run(source, self.overflow)?;
        let flags = exact::<1>(
            source,
            "limit done",
            candidate.done,
            reference.done,
            world_count(),
        )?;
        let niter = exact::<4>(
            source,
            "limit niter",
            candidate.niter,
            reference.niter,
            world_count(),
        )?;
        let overflow = exact::<4>(
            source,
            "limit overflow",
            candidate.overflow,
            reference.overflow,
            world_count(),
        )?;
        let count = exact::<4>(
            source,
            "limit remaining",
            candidate.remaining,
            reference.remaining,
            1,
        )?;
        if flags[world] != [1]
            || u32::from_le_bytes(niter[world]) != self.options.limit
            || i32::from_le_bytes(overflow[world]) & ITERATIONS_OVERFLOW == 0
            || u32::from_le_bytes(count[0]) as usize != unfinished - 1
        {
            return Err("failed to retire a Newton world at its iteration limit".into());
        }
        println!(
            "Newton iteration limit: stopped world {world} at iteration {}",
            self.options.limit
        );
        Ok(3 * world_count() + 1)
    }
}

impl Options {
    fn prepare(source: &Source<'_>, inputs: &Inputs<'_>) -> Result<Self> {
        let [inertia, alpha, improvement, _, _, mass] = inputs.line.convergence_inputs();
        let [gradient, grad_dot, scale] = inputs.gradient.convergence_inputs();
        let tolerance = f64::from_le_bytes(source.words("tolerance", 1)?[0]) as f32;
        let limit = u32::try_from(i64::from_le_bytes(source.words("iteration_limit", 1)?[0]))?;
        if !crate::resident_limits::config().mjlab_update.is_empty() && limit != 10 {
            return Err(format!("MJLab requires 10 Newton iterations, got {limit}").into());
        }
        if !tolerance.is_finite() || tolerance <= 0.0 || !(1..=i32::MAX as u32).contains(&limit) {
            return Err("invalid Newton convergence options".into());
        }
        let tol = source.upload(&[tolerance.to_le_bytes()], 0)?;
        Ok(Self {
            stop: vec![
                domain(&[world_count()], 1),
                contiguous(tol, 4, &[1]),
                Arg::Unsigned(limit),
                world(inertia),
                world(grad_dot),
                world(inputs.search.decrement()),
                world(improvement),
                world(alpha),
            ],
            recovery: vec![
                domain(&[world_count(), DOFS], 1),
                world(inputs.active),
                dofs(inputs.smooth_force),
                dofs(mass),
                dofs(gradient),
                world(scale),
            ],
            initially_done: (0..world_count())
                .map(|i| [u8::from(inputs.routing.initially_done(i))])
                .collect(),
            limit,
        })
    }
}

impl Batch {
    fn new(
        source: &Source<'_>,
        options: &Options,
        (stop_module, stop_symbol): (CUmodule, String),
        (recover_module, recover_symbol): (CUmodule, String),
        probe: Option<usize>,
    ) -> Result<Self> {
        let done = source.upload(&options.initially_done, 0)?;
        let mut initial_niter = vec![[0; 4]; world_count()];
        if let Some(world) = probe {
            initial_niter[world] = (options.limit - 1).to_le_bytes();
        }
        let niter = source.upload(&initial_niter, 0)?;
        let overflow = source.output(world_count())?;
        let count = options
            .initially_done
            .iter()
            .filter(|&&flag| flag == [0])
            .count() as u32;
        let remaining = source.upload(&[count.to_le_bytes()], 0)?;
        let force = source.output(world_count() * DOFS)?;
        let done_field = contiguous(done, 1, &[world_count()]);
        let mut stop = options.stop.clone();
        stop.extend([
            done_field.clone(),
            world(niter),
            world(overflow),
            contiguous(remaining, 4, &[1]),
            done_field,
        ]);
        let mut recover = options.recovery.clone();
        recover.push(dofs(force));
        Ok(Self {
            stop: Entry {
                module: stop_module,
                symbol: stop_symbol,
                args: stop,
            },
            recover: Entry {
                module: recover_module,
                symbol: recover_symbol,
                args: recover,
            },
            done,
            niter,
            overflow,
            remaining,
            force,
        })
    }

    fn with_limit_probe(
        &self,
        source: &Source<'_>,
        options: &Options,
        world: usize,
    ) -> Result<Self> {
        Self::new(
            source,
            options,
            (self.stop.module, self.stop.symbol.clone()),
            (self.recover.module, self.recover.symbol.clone()),
            Some(world),
        )
    }

    fn run(&self, source: &Source<'_>, overflow: CUdeviceptr) -> Result<()> {
        let stages = [
            CudaGraphStage::Copy {
                source: overflow,
                destination: self.overflow,
                bytes: world_count() * size_of::<i32>(),
                predecessors: &[],
            },
            self.stop.stage(source, world_count(), &[0])?,
            self.recover.stage(source, gradient_cells(), &[1])?,
        ];
        let graph = unsafe { source.device.build_graph(&stages) }?;
        unsafe { graph.enqueue(CUstream::null()) }?;
        source.device.synchronize()?;
        Ok(())
    }
}

impl Entry {
    fn stage<'a>(
        &'a self,
        source: &Source<'_>,
        threads: usize,
        predecessors: &'a [usize],
    ) -> Result<CudaGraphStage<'a>> {
        Ok(CudaGraphStage::Kernel(CudaKernelStage {
            function: source.device.get_function(self.module, &self.symbol)?,
            grid: [u32::try_from(threads)?.div_ceil(BLOCK), 1, 1],
            block: [BLOCK, 1, 1],
            shared_bytes: 0,
            arguments: &self.args,
            predecessors,
        }))
    }
}

fn next_symbol(args: &mut impl Iterator<Item = OsString>) -> Result<String> {
    args.next()
        .ok_or("missing pinned convergence symbol")?
        .into_string()
        .map_err(|_| "invalid pinned convergence symbol".into())
}

fn world(pointer: CUdeviceptr) -> Arg {
    contiguous(pointer, 4, &[world_count()])
}

fn dofs(pointer: CUdeviceptr) -> Arg {
    contiguous(pointer, 4, &[world_count(), DOFS])
}

fn read<const WIDTH: usize>(
    source: &Source<'_>,
    pointer: CUdeviceptr,
    count: usize,
) -> Result<Vec<[u8; WIDTH]>> {
    let mut bytes = vec![0; count * WIDTH];
    source.device.copy_bytes_d2h(&mut bytes, pointer)?;
    Ok(bytes.as_chunks().0.to_vec())
}

fn exact<const WIDTH: usize>(
    source: &Source<'_>,
    name: &str,
    got: CUdeviceptr,
    reference: CUdeviceptr,
    count: usize,
) -> Result<Vec<[u8; WIDTH]>> {
    let got = read::<WIDTH>(source, got, count)?;
    let expected = read::<WIDTH>(source, reference, count)?;
    if let Some(i) = got.iter().zip(&expected).position(|(a, b)| a != b) {
        return Err(format!(
            "{name}, index {i}: expected {:02x?}, got {:02x?}",
            expected[i], got[i]
        )
        .into());
    }
    Ok(got)
}

fn check_completed(
    source: &Source<'_>,
    name: &str,
    done: &[[u8; 1]],
    values: &[[u8; 4]],
) -> Result<usize> {
    let expected = source.words::<4>(name, world_count() * DOFS)?;
    let mut compared = 0;
    for (world, (got, archived)) in values
        .as_chunks::<DOFS>()
        .0
        .iter()
        .zip(expected.as_chunks::<DOFS>().0)
        .enumerate()
    {
        if done[world] == [0] {
            continue;
        }
        if let Some(axis) = got.iter().zip(archived).position(|(a, b)| a != b) {
            return Err(format!(
                "completed world {world}, {name} coordinate {axis}: expected {:02x?}, got {:02x?}",
                archived[axis], got[axis]
            )
            .into());
        }
        compared += got.len();
    }
    Ok(compared)
}
