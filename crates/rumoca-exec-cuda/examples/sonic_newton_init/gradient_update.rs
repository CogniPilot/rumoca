// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Live retained-direction and deterministic gradient rebuild after the line search.

use crate::{
    Arg, BLOCK, CUdeviceptr, CUmodule, CUstream, CudaGraphStage, CudaKernelStage, DOFS, Result,
    Routing, Source, compare, force_transpose, gradient, gradient_cells, gradient_scatter, line,
    row_update, search,
    warp_abi::{contiguous, domain},
    world_count, worlds,
};
use std::path::Path;

pub(crate) struct Inputs<'a> {
    pub(crate) routing: &'a Routing,
    pub(crate) initial: &'a gradient::Replay,
    pub(crate) search: &'a search::Replay,
    pub(crate) line: &'a line::Replay,
    pub(crate) rows: &'a row_update::Replay,
    pub(crate) scatter_artifacts: Option<[&'a Path; 2]>,
}

pub(crate) struct Replay {
    module: CUmodule,
    initial: [CUdeviceptr; 4],
    pub(crate) outputs: [CUdeviceptr; 4],
    scale: CUdeviceptr,
    unchanged: CUdeviceptr,
    changed: CUdeviceptr,
    update_args: [Arg; 8],
    gate_args: [Arg; 3],
    rebuild_args: [Vec<Arg>; 3],
    scatter: Option<gradient_scatter::Replay>,
    transpose: Option<force_transpose::Replay>,
}

impl Replay {
    pub(crate) fn scatter(&self) -> Option<&gradient_scatter::Replay> {
        self.scatter.as_ref()
    }

    pub(crate) fn transpose(&self) -> Option<&force_transpose::Replay> {
        self.transpose.as_ref()
    }

    pub(crate) fn publish_first(&self, source: &Source<'_>) -> Result<()> {
        if let (Some(transpose), Some(scatter)) = (&self.transpose, &self.scatter) {
            transpose.publish(source, CUstream::null())?;
            scatter.enqueue_producer(source)?;
        }
        self.publish(source, CUstream::null())
    }

    pub(crate) fn publish(&self, source: &Source<'_>, stream: CUstream) -> Result<()> {
        if let Some(scatter) = &self.scatter {
            scatter.publish(source, stream)?;
        }
        Ok(())
    }

    pub(crate) fn unchanged(&self) -> CUdeviceptr {
        self.unchanged
    }

    pub(crate) fn iteration(
        &self,
        source: &Source<'_>,
        init: CUmodule,
        buffers: &crate::iteration::Buffers,
    ) -> Result<Vec<crate::iteration::Kernel>> {
        let [domain, changes, alpha, _, norm, _, scale, unchanged] = self.update_args.clone();
        let args = vec![
            domain,
            changes,
            alpha,
            world_field(buffers.done, 1),
            norm,
            world_field(buffers.decrement, 4),
            scale,
            unchanged,
        ];
        // With a transpose the rows are already addressed by the narrow
        // change counts. Only the legacy gather needs a widened mask.
        if self.transpose.is_some() {
            return Ok(vec![crate::iteration::Kernel::linear(
                source,
                self.module,
                "sonic_newton_gradient_update",
                1,
                BLOCK,
                args,
                &[],
            )?]);
        }
        [
            (
                self.module,
                "sonic_newton_widen_changed_rows",
                1,
                self.gate_args.to_vec(),
                &[][..],
            ),
            (
                self.module,
                "sonic_newton_gradient_update",
                1,
                args,
                &[][..],
            ),
            (
                init,
                "sonic_newton_constraint_force",
                DOFS,
                self.rebuild_args[0].clone(),
                &[0][..],
            ),
            (
                init,
                "sonic_newton_gradient",
                DOFS,
                self.rebuild_args[1].clone(),
                &[2][..],
            ),
            (
                init,
                "sonic_newton_gradient_norm",
                1,
                self.rebuild_args[2].clone(),
                &[1, 3][..],
            ),
        ]
        .into_iter()
        .take(self.rebuild_stage_count())
        .map(|(module, name, width, arguments, predecessors)| {
            crate::iteration::Kernel::linear(
                source,
                module,
                name,
                width as u32,
                BLOCK,
                arguments,
                predecessors,
            )
        })
        .collect()
    }

    pub(crate) fn convergence_inputs(&self) -> [CUdeviceptr; 3] {
        [self.outputs[1], self.outputs[2], self.scale]
    }

    pub(crate) fn next_search_inputs(&self) -> [CUdeviceptr; 3] {
        [self.outputs[1], self.outputs[3], self.changed]
    }

    pub(crate) fn prepare(
        source: &Source<'_>,
        inputs: Inputs<'_>,
        artifact: &Path,
    ) -> Result<Self> {
        let (row_force, state_changes) = inputs.rows.gradient_inputs();
        let (alpha, mass_acceleration) = inputs.line.gradient_inputs();
        let [old_force, old_gradient, old_norm] = inputs.initial.outputs();
        let force = source.output(gradient_cells())?;
        let grad = source.output(gradient_cells())?;
        let norm = source.output(world_count())?;
        let decrement = source.output(world_count())?;
        let scale = source.upload(&vec![1_f32.to_le_bytes(); world_count()], 0)?;
        let changed_world = source.upload(&vec![[0; 8]; world_count()], 0)?;
        let unchanged = source.upload(&vec![[0xff]; world_count()], 0)?;
        let done: Vec<_> = (0..world_count())
            .map(|world| [u8::from(inputs.routing.initially_done(world))])
            .collect();
        let done = source.upload(&done, 0)?;
        let transpose = if let Some(topology) = inputs.initial.force_topology() {
            Some(force_transpose::Replay::prepare(
                source,
                inputs
                    .scatter_artifacts
                    .ok_or("Newton force transpose needs radix and binned artifacts")?,
                topology,
                force_transpose::Fields {
                    row_force,
                    generalized: force,
                    changed: state_changes,
                    done,
                },
            )?)
        } else {
            None
        };
        let scatter = if source.root.join("gradient_scatter.cubin").is_file() {
            Some(gradient_scatter::Replay::prepare(
                source,
                inputs.scatter_artifacts.ok_or(
                    "Newton gradient scatter needs independent radix and binned artifacts",
                )?,
                gradient_scatter::Fields {
                    smooth: inputs.initial.smooth(),
                    constraint: force,
                    mass: mass_acceleration,
                    changed: state_changes,
                    done,
                    gradient: grad,
                    norm,
                },
                gradient_scatter::Pass::Stable,
            )?)
        } else {
            None
        };
        Ok(Self {
            module: source.device.load_cubin(artifact)?,
            initial: [old_force, old_gradient, old_norm, inputs.search.decrement()],
            outputs: [force, grad, norm, decrement],
            scale,
            unchanged,
            changed: state_changes,
            update_args: [
                domain(&[world_count()], 1),
                world_field(state_changes, 4),
                world_field(alpha, 4),
                world_field(done, 1),
                world_field(norm, 4),
                world_field(decrement, 4),
                world_field(scale, 4),
                world_field(unchanged, 1),
            ],
            gate_args: [
                Arg::Address(state_changes),
                Arg::Address(changed_world),
                Arg::Unsigned(worlds()),
            ],
            rebuild_args: inputs.initial.iteration_arguments(gradient::NextGradient {
                row_force,
                mass_acceleration,
                changed: changed_world,
                force,
                gradient: grad,
                norm,
            }),
            scatter,
            transpose,
        })
    }

    fn rebuild_stage_count(&self) -> usize {
        if self.transpose.is_some() {
            2
        } else if self.scatter.is_some() {
            3
        } else {
            5
        }
    }

    pub(crate) fn extend_graph<'a>(
        &'a self,
        source: &Source<'_>,
        init_module: CUmodule,
        stages: &mut Vec<CudaGraphStage<'a>>,
    ) -> Result<()> {
        if stages.len() != 14 {
            return Err("gradient update requires tracked constraint rows".into());
        }
        for (field, cells) in [
            gradient_cells(),
            gradient_cells(),
            world_count(),
            world_count(),
        ]
        .into_iter()
        .enumerate()
        {
            stages.push(CudaGraphStage::Copy {
                source: self.initial[field],
                destination: self.outputs[field],
                bytes: cells * size_of::<f32>(),
                predecessors: if field == 3 { &[3] } else { &[] },
            });
        }
        let rebuild = [
            (
                self.module,
                "sonic_newton_widen_changed_rows",
                1,
                &self.gate_args[..],
                &[13][..],
            ),
            (
                self.module,
                "sonic_newton_gradient_update",
                1,
                &self.update_args[..],
                &[13, 16, 17][..],
            ),
            (
                init_module,
                "sonic_newton_constraint_force",
                DOFS,
                &self.rebuild_args[0],
                &[14, 18][..],
            ),
            (
                init_module,
                "sonic_newton_gradient",
                DOFS,
                &self.rebuild_args[1],
                &[15, 20][..],
            ),
            (
                init_module,
                "sonic_newton_gradient_norm",
                1,
                &self.rebuild_args[2],
                &[19, 21][..],
            ),
        ];
        for (module, entry, cells, arguments, predecessors) in
            rebuild.into_iter().take(self.rebuild_stage_count())
        {
            stages.push(CudaGraphStage::Kernel(CudaKernelStage {
                function: source.device.get_function(module, entry)?,
                grid: [(worlds() * cells as u32).div_ceil(BLOCK), 1, 1],
                block: [BLOCK, 1, 1],
                shared_bytes: 0,
                arguments,
                predecessors,
            }));
        }
        if let Some(transpose) = &self.transpose {
            stages.extend(
                transpose
                    .stages([&[14, 18], &[20]])
                    .into_iter()
                    .map(CudaGraphStage::Kernel),
            );
        } else if let Some(scatter) = &self.scatter {
            stages.push(CudaGraphStage::Kernel(scatter.stage(&[15, 19, 20])));
        }
        Ok(())
    }

    pub(crate) fn compare(&self, source: &Source<'_>, routing: &Routing) -> Result<usize> {
        if let Some(transpose) = &self.transpose {
            transpose.compare_records(source)?;
        }
        if let Some(scatter) = &self.scatter {
            scatter.compare_records(source)?;
        }
        let [force, gradient, norm, decrement] = self.outputs;
        let mut total = 0;
        for (name, output, width) in [
            ("post_line_qfrc_constraint", force, DOFS),
            ("post_line_grad", gradient, DOFS),
            ("post_line_grad_dot", norm, 1),
            ("post_line_newton_decrement", decrement, 1),
        ] {
            total += compare(source, name, output, width, |world| {
                width * usize::from(routing.rows(world) > 0)
            })?;
        }
        total += compare(source, "post_line_grad_scale", self.scale, 1, |_| 1)?;
        total += compare(
            source,
            "post_line_state_changed_count",
            self.changed,
            1,
            |_| 1,
        )?;
        let mut flags = vec![0; world_count()];
        source.device.copy_bytes_d2h(&mut flags, self.unchanged)?;
        let expected = source.words::<1>("post_line_search_unchanged", world_count())?;
        if let Some(world) = flags
            .iter()
            .zip(&expected)
            .position(|(flag, &[expected])| *flag != expected)
        {
            return Err(format!("wrong search reuse flag in world {world}").into());
        }
        total += flags.len();
        println!("Newton post-line gradient: {total} bitwise values");
        Ok(total)
    }
}

fn world_field(pointer: CUdeviceptr, bytes: usize) -> Arg {
    contiguous(pointer, bytes, &[world_count()])
}
