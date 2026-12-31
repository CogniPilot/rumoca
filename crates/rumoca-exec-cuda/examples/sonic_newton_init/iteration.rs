// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Launch ordering follows MuJoCo Warp 4.1.0, solver.py.
// Copyright 2025 The Newton Developers.

//! Replay the remaining Newton iterations on the resident solver buffers.

mod occupancy;
mod profile;
pub(crate) use occupancy::{Budget, Ownership};
pub(crate) use profile::LaunchProfile;

use crate::hessian::scatter::Scatter;
use crate::{
    Arg, CUdeviceptr, CUmodule, CUstream, CudaGraphStage, CudaKernelStage, DOFS, ROWS, Result,
    Routing, Source, State, compare, convergence, euler, gradient_update, hessian, line, ray,
    row_update, search, worlds,
};
use rumoca_exec_cuda::{
    CUfunction, CudaGraphSection,
    CudaGraphSection::{Capture, Parallel, Stages},
    CudaWhileGraph, CudaWhileSection,
};
use rumoca_phase_schedule::worksharing::cyclic::Cyclic;

pub(crate) struct Buffers {
    pub(crate) done: CUdeviceptr,
    pub(crate) overflow: CUdeviceptr,
    pub(crate) direction: CUdeviceptr,
    pub(crate) squared: CUdeviceptr,
    pub(crate) decrement: CUdeviceptr,
    pub(crate) scale: CUdeviceptr,
    pub(crate) unchanged: CUdeviceptr,
}

impl Ownership {
    // Row counters with an ordered prefix never request Sparse ownership.
    // Indexed Hessians publish by destination. Legacy scatter keys include
    // the physical worker, so they cannot be repartitioned.
    fn independent_team(self, source: &Source<'_>) -> Result<Option<u32>> {
        let cfg = crate::resident_limits::config();
        if source.launch_profile.is_some() || (!cfg.profile_groups && cfg.map_target.is_none()) {
            return Ok(None);
        }
        Ok(match self {
            Self::Sparse => Some(1),
            Self::InitialGroup | Self::DeltaGroup
                if source.root.join("fused_scatter").try_exists()? =>
            {
                Some(hessian::WARP)
            }
            _ => None,
        })
    }

    pub(crate) fn live_width(
        self,
        source: &Source<'_>,
        module: CUmodule,
        entry: &str,
        block: u32,
        captured: u32,
        shared_bytes: u32,
    ) -> Result<u32> {
        let Some(worlds) = crate::resident_limits::config().mjlab_live_worlds else {
            return Ok(captured);
        };
        if let Some(width) = source
            .launch_profile
            .and_then(|profile| profile.width(self))
        {
            if width > captured {
                return Err(
                    format!("{entry} reference width {width} exceeds capacity {captured}").into(),
                );
            }
            println!("Live MJLab {entry} reference width {width} per world (capture {captured})");
            return Ok(width);
        }
        let kernel = source.device.get_function(module, entry)?;
        let (threads, blocks) = match self {
            Self::Sparse | Self::Contact => source.device.suggested_launch(kernel, shared_bytes)?,
            _ => (
                block,
                source
                    .device
                    .resident_blocks_with_shared(kernel, block, shared_bytes)?,
            ),
        };
        let width = self
            .width(worlds, captured, source.row_budget, threads, blocks)
            .ok_or_else(|| format!("{entry} has no valid strided launch at {block} threads"))?;
        let width = if shared_bytes == 0
            && captured >= hessian::WARP
            && let Some(team) = self.independent_team(source)?
        {
            let grid = Cyclic::new(worlds, captured, team, hessian::WARP, block)
                .ok_or("invalid cyclic map layout")?;
            let baseline = grid.groups(width).ok_or("invalid initial cyclic stride")?;
            let selected = crate::linear_launch::choose(
                source.device,
                kernel,
                entry,
                (grid, baseline).into(),
            )?;
            grid.assign(selected.coordinate)
                .ok_or("invalid cyclic selection")?
                .workers()
        } else {
            width
        };
        println!("Live MJLab {entry} width {width} per world (capture {captured})");
        Ok(width)
    }
}

pub(crate) struct Kernel {
    function: CUfunction,
    grid: [u32; 3],
    block: [u32; 3],
    shared_bytes: u32,
    args: Vec<Arg>,
    predecessors: Vec<usize>,
}

pub(crate) struct Inputs<'a> {
    pub(crate) init: CUmodule,
    pub(crate) ray: &'a ray::Replay,
    pub(crate) line: &'a line::Replay,
    pub(crate) rows: &'a row_update::Replay,
    pub(crate) gradient: &'a gradient_update::Replay,
    pub(crate) search: &'a search::NextReplay,
    pub(crate) convergence: &'a convergence::Replay,
}

impl Kernel {
    pub(crate) fn bind(
        source: &Source<'_>,
        module: CUmodule,
        entry: &str,
        (grid, block, shared_bytes): ([u32; 3], [u32; 3], u32),
        args: Vec<Arg>,
        predecessors: &[usize],
    ) -> Result<Self> {
        Ok(Self {
            function: source.device.get_function(module, entry)?,
            grid,
            block,
            shared_bytes,
            args,
            predecessors: predecessors.to_vec(),
        })
    }

    pub(crate) fn independent(
        source: &Source<'_>,
        module: CUmodule,
        entry: &str,
        cells: u32,
        block: u32,
        args: Vec<Arg>,
        predecessors: &[usize],
    ) -> Result<Self> {
        let function = source.device.get_function(module, entry)?;
        let partition = crate::linear_launch::partition(
            source.device,
            function,
            entry,
            worlds(),
            cells,
            block,
        )?;
        Ok(Self {
            function,
            grid: [partition.blocks(), 1, 1],
            block: [partition.threads(), 1, 1],
            shared_bytes: 0,
            args,
            predecessors: predecessors.to_vec(),
        })
    }

    pub(crate) fn linear(
        source: &Source<'_>,
        module: CUmodule,
        entry: &str,
        cells: u32,
        block: u32,
        args: Vec<Arg>,
        predecessors: &[usize],
    ) -> Result<Self> {
        Self::bind(
            source,
            module,
            entry,
            ([(worlds() * cells).div_ceil(block), 1, 1], [block, 1, 1], 0),
            args,
            predecessors,
        )
    }

    pub(crate) fn rebind(launch: CudaKernelStage<'_>, args: Vec<Arg>) -> Self {
        Self {
            function: launch.function,
            grid: launch.grid,
            block: launch.block,
            shared_bytes: launch.shared_bytes,
            args,
            predecessors: launch.predecessors.to_vec(),
        }
    }

    pub(crate) fn stage(&self) -> CudaGraphStage<'_> {
        CudaGraphStage::Kernel(CudaKernelStage {
            function: self.function,
            grid: self.grid,
            block: self.block,
            shared_bytes: self.shared_bytes,
            arguments: &self.args,
            predecessors: &self.predecessors,
        })
    }
}

// Visit the matrix branch before the gradient branch in the same order as
// graph capture. Atomic producers already publish to the final destination.
pub(crate) fn append_publication<'a>(
    branch: &mut Vec<CudaGraphSection<'_>>,
    publishers: &mut Vec<&'a Scatter>,
    scatter: Option<&'a Scatter>,
) {
    if let Some(records) = scatter.filter(|s| !s.is_atomic()) {
        publishers.push(records);
        branch.push(Capture);
    }
}

impl Inputs<'_> {
    fn buffers(&self) -> Buffers {
        let [done, overflow, _] = self.convergence.live_status();
        let [direction, squared, decrement] = self.search.live_direction();
        let [_, _, scale] = self.gradient.convergence_inputs();
        Buffers {
            done,
            overflow,
            direction,
            squared,
            decrement,
            scale,
            unchanged: self.gradient.unchanged(),
        }
    }

    pub(crate) fn graph<'device>(
        &self,
        source: &Source<'device>,
        hessian: &hessian::incremental::Replay,
        euler: Option<&euler::Replay>,
        setup: &[CudaWhileSection<'_>],
        capture_setup: impl FnMut(usize, CUstream) -> Result<()>,
    ) -> Result<(crate::CudaGraph<'device>, CUdeviceptr, CUdeviceptr)> {
        let buffers = self.buffers();
        let mut update = self
            .ray
            .iteration(source, buffers.direction, buffers.unchanged)?;
        update.push(self.line.iteration(source, &buffers)?);
        update.extend(self.rows.iteration(source, buffers.done)?);
        let scatter = self.gradient.scatter();
        let transpose = self.gradient.transpose();
        let transpose_kernels = transpose.map(|t| t.iteration(buffers.done, [&[], &[0, 1, 2]]));
        let mut force = Vec::new();
        if let (Some(t), Some(kernels)) = (transpose, &transpose_kernels) {
            force.extend(t.reset_stages());
            force.extend(kernels.iter().map(Kernel::stage));
        }
        let reset = self.gradient.iteration(source, self.init, &buffers)?;
        let mut gradient: Vec<_> = reset.iter().map(Kernel::stage).collect();
        let producer = scatter.map(|scatter| {
            let parents: &[usize] = match (transpose.is_some(), scatter.uses_records()) {
                (true, true) => &[0, 1, 2],
                (true, false) => &[0],
                (false, true) => &[1, 2, 3, 4],
                (false, false) => &[1, 2],
            };
            scatter.iteration(buffers.done, parents)
        });
        if let (Some(scatter), Some(producer)) = (scatter, &producer) {
            for stage in scatter.reset_stages() {
                gradient.push(stage);
            }
            gradient.push(producer.stage());
        }
        let delta = hessian.iteration(source)?;
        let mut matrix = Vec::from(hessian.reset_stages());
        matrix.push(delta.stage());
        let probe = match transpose {
            Some(t) => source.peak_probe(&hessian.scatter, &t.scatter, 1)?,
            None if source.peaks.is_some() => {
                return Err("missing transpose for calibration".into());
            }
            None => None,
        };
        let peaks: Vec<_> = probe.iter().map(Kernel::stage).collect();
        let mut finish = self.search.iteration(source, buffers.done)?;
        let final_search = finish.len() - 1;
        finish.push(self.convergence.iteration(source, &[final_search])?);
        let before: Vec<_> = update.iter().map(Kernel::stage).collect();
        let after: Vec<_> = finish.iter().map(Kernel::stage).collect();
        let iterations = source.output(1)?;
        let include_first = !setup.is_empty();
        let enter = self
            .convergence
            .loop_arguments(iterations, false, include_first);
        let repeat = self
            .convergence
            .loop_arguments(iterations, true, include_first);
        let (exit, final_force) = self.convergence.final_force(source)?;
        // Each branch owns its record buffers and publishes before Cholesky.
        let mut publishers = Vec::new();
        let mut side = vec![Stages(&matrix)];
        append_publication(&mut side, &mut publishers, Some(&hessian.scatter));
        let mut main = vec![Stages(&force)];
        append_publication(&mut main, &mut publishers, transpose.map(|t| &t.scatter));
        main.push(Stages(&gradient));
        append_publication(
            &mut main,
            &mut publishers,
            scatter.and_then(|s| s.publication()),
        );
        self.rows
            .with_passes(source, &before, before.len() - 1, |before| {
                let body = [
                    Stages(before),
                    Parallel(&side, &main),
                    Stages(&peaks),
                    Stages(&after),
                ];
                let stages = CudaWhileGraph {
                    enter: self.convergence.loop_control(source, &enter)?,
                    body: &body,
                    repeat: self.convergence.loop_control(source, &repeat)?,
                    exit,
                };
                let tail = euler.map_or_else(Vec::new, euler::Replay::stages);
                let graph = unsafe {
                    source.device.build_while_graph_with_sections(
                        setup,
                        &stages,
                        &tail,
                        capture_setup,
                        |ordinal, stream| publishers[ordinal].enqueue(source.device, stream),
                    )
                }?;
                Ok((graph, iterations, final_force))
            })
    }

    fn run(
        &self,
        source: &Source<'_>,
        hessian: &mut hessian::incremental::Replay,
        euler: Option<&euler::Replay>,
    ) -> Result<(u32, CUdeviceptr)> {
        let (graph, iterations, force) = self.graph(source, hessian, euler, &[], |_, _| Ok(()))?;
        let elapsed = unsafe {
            source
                .device
                .graph_timer()?
                .measure(&graph, CUstream::null())
        }?;
        let label = if euler.is_some() {
            "Newton continuation, recovery and Euler"
        } else {
            "Newton continuation and recovery"
        };
        println!(
            "{label}: {:.3} ms (CUDA events, one replay)",
            elapsed.as_secs_f64() * 1_000.0
        );
        let remaining = self.convergence.remaining(source)?;
        if remaining != 0 {
            return Err(format!("{remaining} Newton worlds remain at the iteration limit").into());
        }
        self.rows.check_fault(source)?;
        hessian.check_fault(source)?;
        if let Some(scatter) = self.gradient.scatter() {
            scatter.check_fault(source)?;
        }
        if let Some(transpose) = self.gradient.transpose() {
            transpose.check_fault(source)?;
        }
        let mut result = [0; 4];
        source.device.copy_bytes_d2h(&mut result, iterations)?;
        Ok((u32::from_le_bytes(result), force))
    }

    pub(crate) fn verify(
        &self,
        source: &Source<'_>,
        routing: &Routing,
        hessian: &mut hessian::incremental::Replay,
        state: &State,
    ) -> Result<usize> {
        let [_, _, _, _, acceleration, mass] = self.line.convergence_inputs();
        let euler = euler::Replay::prepare(source, state, acceleration, mass, None)?;
        let (iterations, recovered) = self.run(source, hessian, euler.as_ref())?;
        let [force, state] = self.rows.outputs();
        let [_, _, niter] = self.convergence.live_status();
        let mut total = compare(source, "qacc", acceleration, DOFS, |_| DOFS)?
            + compare(source, "qfrc_constraint", recovered, DOFS, |_| DOFS)?
            + compare(source, "solver_niter", niter, 1, |_| 1)?
            + compare(source, "Ma", mass, DOFS, |world| {
                DOFS * usize::from(routing.rows(world) > 0)
            })?
            + compare(source, "force", force, ROWS, |world| routing.rows(world))?
            + compare(source, "state", state, ROWS, |world| routing.rows(world))?;
        println!(
            "Newton complete solve: {total} bitwise values, all worlds retired after {iterations} iterations"
        );
        if let Some(euler) = euler {
            total += euler.compare(source)?;
        }
        Ok(total)
    }
}
