// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Reduce gradient squares either through keyed records or within one warp per world.

use crate::{
    Arg, BLOCK, CUdeviceptr, CUstream, CudaGraphStage, CudaKernelStage, DOFS, Result, Source,
    gradient_cells,
    hessian::scatter::Scatter,
    iteration::Kernel,
    warp_abi::{contiguous, domain},
    world_count, worlds,
};
use rumoca_exec_cuda::CUfunction;
use std::path::{Path, PathBuf};

#[derive(Clone, Copy)]
pub(crate) struct Fields {
    pub(crate) smooth: CUdeviceptr,
    pub(crate) constraint: CUdeviceptr,
    pub(crate) mass: CUdeviceptr,
    pub(crate) changed: CUdeviceptr,
    pub(crate) done: CUdeviceptr,
    pub(crate) gradient: CUdeviceptr,
    pub(crate) norm: CUdeviceptr,
}

pub(crate) struct Replay {
    function: CUfunction,
    fields: Fields,
    arguments: [Arg; 15],
    fault: CUdeviceptr,
    scatter: Option<Scatter>,
    reference: Option<Reference>,
}

struct Reference {
    function: CUfunction,
    libraries: [PathBuf; 2],
}

#[derive(Clone, Copy)]
pub(crate) enum Pass {
    Initial,
    Stable,
}

impl Pass {
    fn entries(self) -> (&'static str, &'static str, &'static str) {
        match self {
            Self::Initial => (
                "sonic_newton_initial_gradient_scatter",
                "warp_initial_gradient.cubin",
                "_update_gradient_grad__locals__kernel_1d29a261_cuda_kernel_forward",
            ),
            Self::Stable => (
                "sonic_newton_stable_gradient_scatter",
                "warp_stable_gradient.cubin",
                "_update_gradient_grad__locals__kernel_214c673c_cuda_kernel_forward",
            ),
        }
    }
}

impl Replay {
    pub(crate) fn prepare(
        source: &Source<'_>,
        libraries: [&Path; 2],
        fields: Fields,
        pass: Pass,
    ) -> Result<Self> {
        let (entry, reference_path, reference_entry) = pass.entries();
        let path = source.root.join("gradient_scatter.cubin");
        let module = source.device.load_cubin(&path)?;
        let reference = source.reference(|| {
            let pinned = source
                .device
                .load_cubin(&source.root.join(reference_path))?;
            Ok(Reference {
                function: source.device.get_function(pinned, reference_entry)?,
                libraries: libraries.map(Path::to_owned),
            })
        })?;
        let (entry, scatter) = if source.root.join("warp_gradient").try_exists()? {
            if !source.standalone {
                return Err("warp-local gradient requires standalone rollout".into());
            }
            let name = match pass {
                Pass::Initial => "sonic_newton_initial_gradient_warp",
                Pass::Stable => "sonic_newton_stable_gradient_warp",
            };
            (name, None)
        } else {
            let [radix, binned] = libraries;
            let scatter = Scatter::prepare(
                source,
                radix,
                binned,
                gradient_cells(),
                fields.norm,
                world_count(),
            )?;
            (entry, Some(scatter))
        };
        let fault = source.upload(&[0_i32.to_le_bytes()], 0)?;
        let arguments = arguments(fields, fault, scatter.as_ref());
        Ok(Self {
            function: source.device.get_function(module, entry)?,
            fields,
            arguments,
            fault,
            scatter,
            reference,
        })
    }

    fn kernel<'a>(&self, arguments: &'a [Arg], predecessors: &'a [usize]) -> CudaKernelStage<'a> {
        let (blocks, threads) = if self.scatter.is_some() {
            ((gradient_cells() as u32).div_ceil(BLOCK), BLOCK)
        } else {
            (worlds(), 32)
        };
        CudaKernelStage {
            function: self.function,
            grid: [blocks, 1, 1],
            block: [threads, 1, 1],
            shared_bytes: 0,
            arguments,
            predecessors,
        }
    }

    pub(crate) fn stage(&self, predecessors: &'static [usize]) -> CudaKernelStage<'_> {
        self.kernel(&self.arguments, predecessors)
    }

    pub(crate) fn iteration(&self, done: CUdeviceptr, predecessors: &[usize]) -> Kernel {
        let fields = Fields {
            done,
            ..self.fields
        };
        let args = arguments(fields, self.fault, self.scatter.as_ref());
        Kernel::rebind(self.kernel(&[], predecessors), args.into())
    }

    pub(crate) fn reset_stages(&self) -> impl Iterator<Item = CudaGraphStage<'static>> {
        self.scatter.iter().flat_map(Scatter::reset_stages)
    }

    pub(crate) fn uses_records(&self) -> bool {
        self.scatter.is_some()
    }

    pub(crate) fn publication(&self) -> Option<&Scatter> {
        self.scatter.as_ref()
    }

    pub(crate) fn publish(&self, source: &Source<'_>, stream: CUstream) -> Result<()> {
        if let Some(scatter) = &self.scatter {
            scatter.enqueue(source.device, stream)?;
        }
        Ok(())
    }

    pub(crate) fn enqueue_producer(&self, source: &Source<'_>) -> Result<()> {
        let graph = unsafe { source.device.build_kernel_graph(&[self.stage(&[])]) }?;
        unsafe { graph.enqueue(CUstream::null()) }?;
        Ok(())
    }

    pub(crate) fn compare_records(&self, source: &Source<'_>) -> Result<()> {
        self.check_fault(source)?;
        let fields = Fields {
            gradient: source.output(gradient_cells())?,
            norm: source.output(world_count())?,
            ..self.fields
        };
        let reference = self
            .reference
            .as_ref()
            .ok_or("missing diagnostic gradient scatter")?;
        let [radix, binned] = reference.libraries.each_ref();
        let scatter = Scatter::prepare(
            source,
            radix,
            binned,
            gradient_cells(),
            fields.norm,
            world_count(),
        )?;
        let fault = source.upload(&[0_i32.to_le_bytes()], 0)?;
        let args = arguments(fields, fault, Some(&scatter));
        let stage = CudaKernelStage {
            function: reference.function,
            ..self.kernel(&args, &[])
        };
        let graph = unsafe { source.device.build_kernel_graph(&[stage]) }?;
        unsafe { graph.enqueue(CUstream::null()) }?;
        let compared = self
            .scatter
            .as_ref()
            .ok_or("gradient record comparison requires keyed reduction")?
            .compare_records(source.device, &scatter, "Newton gradient scatter")?;
        println!(
            "Newton gradient scatter: {compared} contribution keys and Binary32 squares matched pinned Warp bitwise"
        );
        Ok(())
    }

    pub(crate) fn check_fault(&self, source: &Source<'_>) -> Result<()> {
        let mut flag = [0; 4];
        source.device.copy_bytes_d2h(&mut flag, self.fault)?;
        if flag != [0; 4] {
            if !self.uses_records() {
                return Err("warp-local gradient launch or contribution failed".into());
            }
            return Err("Newton gradient scatter exceeded its DOF capacity".into());
        }
        Ok(())
    }
}

fn arguments(fields: Fields, fault: CUdeviceptr, scatter: Option<&Scatter>) -> [Arg; 15] {
    let dofs = |address| contiguous(address, 4, &[world_count(), DOFS]);
    let empty = || Arg::Aggregate(Box::new([0; 4]));
    [
        domain(&[world_count(), DOFS], 1),
        dofs(fields.smooth),
        dofs(fields.constraint),
        dofs(fields.mass),
        contiguous(fields.changed, 4, &[world_count()]),
        contiguous(fields.done, 1, &[world_count()]),
        dofs(fields.gradient),
        contiguous(fields.norm, 4, &[world_count()]),
        Arg::Unsigned(1),
        Arg::Unsigned(0),
        Arg::Address(fault),
        empty(),
        empty(),
        empty(),
        scatter.map_or_else(empty, Scatter::descriptor),
    ]
}
