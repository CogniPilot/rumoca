// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the checked CUDA blocked search with one warp per captured world.

use crate::{
    Arg, CUdeviceptr, CudaGraphStage, CudaKernelStage, DOFS, Result, Source, WORLDS,
    hessian::PADDED,
    iteration::Kernel,
    warp_abi::{contiguous, domain},
};
use rumoca_exec_cuda::{CUfunction, CudaGraph};

mod deployment;

const WORLDS_USIZE: usize = WORLDS as usize;
const LANES: u32 = 32;
const SHARED: u32 = 7504;

pub(crate) fn replace_initial<'device>(
    source: &Source<'device>,
    initial: CudaKernelStage<'_>,
    downstream: &[CudaGraphStage<'_>],
    replaced: usize,
) -> Result<CudaGraph<'device>> {
    // The downstream fixtures use the original four-stage search indices.
    // Preserve their ordering when the initial factor and solve share one node.
    let dependencies: Vec<Vec<_>> = downstream
        .iter()
        .map(|stage| {
            stage
                .predecessors()
                .iter()
                .map(|&predecessor| {
                    if predecessor < replaced {
                        0
                    } else {
                        predecessor - replaced + 1
                    }
                })
                .collect()
        })
        .collect();
    let mut stages = vec![CudaGraphStage::Kernel(initial)];
    for (stage, predecessors) in downstream.iter().zip(&dependencies) {
        stages.push(stage.with_predecessors(predecessors));
    }
    Ok(unsafe { source.device.build_graph(&stages) }?)
}

#[derive(Clone, Copy)]
pub(crate) struct Inputs {
    pub(crate) hessian: CUdeviceptr,
    pub(crate) gradient: CUdeviceptr,
}

#[derive(Clone, Copy)]
pub(crate) struct Changes {
    pub(crate) state: CUdeviceptr,
    pub(crate) quadratic: CUdeviceptr,
}

pub(crate) struct Initial {
    function: CUfunction,
    stable: CUfunction,
    arguments: [Arg; 9],
    done: CUdeviceptr,
}

pub(crate) struct Stable {
    function: CUfunction,
    arguments: [Arg; 11],
}

impl Initial {
    pub(crate) fn compare_deployment(&self, source: &Source<'_>) -> Result<()> {
        deployment::compare(source, self)
    }

    pub(crate) fn prepare(
        source: &Source<'_>,
        inputs: Inputs,
        outputs: [CUdeviceptr; 4],
    ) -> Result<Option<Self>> {
        let image = source.root.join("cooperative_search.cubin");
        if !image.is_file() {
            return Ok(None);
        }
        let module = source.device.load_cubin(&image)?;
        let done: Vec<_> = if crate::contact_rows::prefix::always_constrained(source)? {
            vec![[0]; WORLDS_USIZE]
        } else {
            source
                .words::<8>("nefc", WORLDS_USIZE)?
                .iter()
                .map(|&rows| [u8::from(i64::from_le_bytes(rows) == 0)])
                .collect()
        };
        let done = source.upload(&done, 0)?;
        let [factor, search, squared, decrement] = result_arguments(outputs);
        Ok(Some(Self {
            function: source
                .device
                .get_function(module, "sonic_newton_cooperative_initial")?,
            stable: source
                .device
                .get_function(module, "sonic_newton_cooperative_stable")?,
            arguments: [
                domain(&[WORLDS_USIZE], LANES as usize),
                world(0, 4),
                world(done, 1),
                vector(inputs.gradient),
                matrix(inputs.hessian),
                factor,
                search,
                squared,
                decrement,
            ],
            done,
        }))
    }

    pub(crate) fn stage(&self) -> CudaKernelStage<'_> {
        kernel(self.function, &self.arguments, &[])
    }

    pub(crate) fn stable(
        &self,
        inputs: Inputs,
        changes: Changes,
        outputs: [CUdeviceptr; 4],
    ) -> Stable {
        let [factor, search, squared, decrement] = result_arguments(outputs);
        Stable {
            function: self.stable,
            arguments: [
                domain(&[WORLDS_USIZE], LANES as usize),
                world(0, 4),
                world(self.done, 1),
                vector(inputs.gradient),
                matrix(inputs.hessian),
                world(changes.quadratic, 4),
                world(changes.state, 4),
                factor,
                search,
                squared,
                decrement,
            ],
        }
    }
}

impl Stable {
    pub(crate) fn stage(&self) -> CudaKernelStage<'_> {
        kernel(self.function, &self.arguments, &[0, 1, 2, 3])
    }

    pub(crate) fn iteration(&self, done: CUdeviceptr) -> Kernel {
        let mut arguments = self.arguments.to_vec();
        arguments[2] = world(done, 1);
        Kernel::rebind(kernel(self.function, &[], &[]), arguments)
    }
}

fn kernel<'a>(
    function: CUfunction,
    arguments: &'a [Arg],
    predecessors: &'a [usize],
) -> CudaKernelStage<'a> {
    CudaKernelStage {
        function,
        grid: [WORLDS, 1, 1],
        block: [LANES, 1, 1],
        shared_bytes: SHARED,
        arguments,
        predecessors,
    }
}

fn world(data: CUdeviceptr, bytes: usize) -> Arg {
    contiguous(data, bytes, &[WORLDS_USIZE])
}

fn vector(data: CUdeviceptr) -> Arg {
    contiguous(data, 4, &[WORLDS_USIZE, DOFS, 1])
}

fn matrix(data: CUdeviceptr) -> Arg {
    contiguous(data, 4, &[WORLDS_USIZE, PADDED, PADDED])
}

fn result_arguments([factor, search, squared, decrement]: [CUdeviceptr; 4]) -> [Arg; 4] {
    [
        matrix(factor),
        vector(search),
        world(squared, 4),
        world(decrement, 4),
    ]
}
