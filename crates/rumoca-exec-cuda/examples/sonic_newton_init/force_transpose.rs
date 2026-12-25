// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind sparse JTDAJ blocks to the deterministic generalized-force scatter.

use crate::{
    Arg, BLOCK, CUdeviceptr, CUstream, CudaGraphStage, CudaKernelStage, DOFS, ROWS, Result,
    Routing, SPARSE, Source, SparseBuffers, WORLDS,
    hessian::scatter::Scatter,
    iteration::Kernel,
    warp_abi::{contiguous, domain},
};
use rumoca_exec_cuda::CUfunction;
use std::path::{Path, PathBuf};

const WORLD_COUNT: usize = WORLDS as usize;
const TILED_BLOCK: u32 = 448;
const TILED_SHARED: u32 = 7168;
const MAX_COLUMNS: usize = 23;
const RECORDS: usize = WORLD_COUNT * ROWS * MAX_COLUMNS;

#[derive(Clone, Copy)]
pub(crate) struct Topology {
    head: CUdeviceptr,
    members: CUdeviceptr,
    groups: CUdeviceptr,
    width: CUdeviceptr,
    row_address: CUdeviceptr,
    column: CUdeviceptr,
    friction_count: CUdeviceptr,
    friction_address: CUdeviceptr,
    jacobian: CUdeviceptr,
}

impl Topology {
    pub(crate) fn prepare(routing: &Routing, sparse: &SparseBuffers) -> Result<Self> {
        if routing
            .entries
            .iter()
            .any(|&word| i64::from_le_bytes(word) > MAX_COLUMNS as i64)
        {
            return Err("Newton force transpose row exceeds the pinned scatter capacity".into());
        }
        let tables = sparse.groups()?;
        Ok(Self {
            head: tables.heads.word,
            members: tables.widths.word,
            groups: tables.counts.word,
            width: sparse.width_word,
            row_address: sparse.start,
            column: sparse.columns_word,
            friction_count: routing.counts.frictions,
            friction_address: tables.friction.word,
            jacobian: sparse.jacobian,
        })
    }
}

#[derive(Clone, Copy)]
pub(crate) struct Fields {
    pub(crate) row_force: CUdeviceptr,
    pub(crate) generalized: CUdeviceptr,
    pub(crate) changed: CUdeviceptr,
    pub(crate) done: CUdeviceptr,
}

pub(crate) struct Replay {
    functions: [CUfunction; 2],
    arguments: Arguments,
    topology: Topology,
    fields: Fields,
    fault: CUdeviceptr,
    pub(crate) scatter: Scatter,
    reference: Option<[CUfunction; 2]>,
    libraries: [PathBuf; 2],
}

impl Replay {
    pub(crate) fn topology(&self) -> Topology {
        self.topology
    }

    pub(crate) fn prepare(
        source: &Source<'_>,
        libraries: [&Path; 2],
        topology: Topology,
        fields: Fields,
    ) -> Result<Self> {
        let generated = source
            .device
            .load_cubin(&source.root.join("force_transpose.cubin"))?;
        let reference = source.reference(|| {
        let pinned = source
            .device
            .load_cubin(&source.root.join("warp_force_transpose.cubin"))?;
        let pinned_seed = source
            .device
            .load_cubin(&source.root.join("warp_force_seed.cubin"))?;
        Ok([
            source.device.get_function(pinned_seed, "_init_qfrc_constraint_sparse__locals__kernel_67bcef72_cuda_kernel_forward")?,
            source.device.get_function(pinned, "_update_constraint_init_qfrc_constraint_blocks__locals__kernel_fbd83333_cuda_kernel_forward")?,
        ])
        })?;
        let [radix, binned] = libraries;
        let scatter = Scatter::prepare(
            source,
            radix,
            binned,
            source.capacities.transpose(RECORDS),
            fields.generalized,
            WORLD_COUNT * DOFS,
        )?;
        let fault = source.upload(&[0_i32.to_le_bytes()], 0)?;
        Ok(Self {
            functions: [
                source
                    .device
                    .get_function(generated, "sonic_newton_force_seed")?,
                source
                    .device
                    .get_function(generated, "sonic_newton_force_transpose")?,
            ],
            arguments: Arguments::bind(topology, fields, fault, &scatter),
            topology,
            fields,
            fault,
            scatter,
            reference,
            libraries: libraries.map(Path::to_owned),
        })
    }

    pub(crate) fn stages<'a>(&'a self, parents: [&'a [usize]; 2]) -> [CudaKernelStage<'a>; 2] {
        stages(self.functions, &self.arguments, parents)
    }

    pub(crate) fn iteration(&self, done: CUdeviceptr, parents: [&[usize]; 2]) -> [Kernel; 2] {
        let fields = Fields {
            done,
            ..self.fields
        };
        let args = Arguments::bind(self.topology, fields, self.fault, &self.scatter);
        let [seed, transpose] = stages(self.functions, &args, parents);
        [
            Kernel::rebind(seed, seed.arguments.to_vec()),
            Kernel::rebind(transpose, transpose.arguments.to_vec()),
        ]
    }

    pub(crate) fn reset_stages(&self) -> [CudaGraphStage<'static>; 2] {
        self.scatter.reset_stages()
    }

    pub(crate) fn publish(&self, source: &Source<'_>, stream: CUstream) -> Result<()> {
        self.scatter.enqueue(source.device, stream)
    }

    pub(crate) fn check_fault(&self, source: &Source<'_>) -> Result<()> {
        let mut flag = [0; 4];
        source.device.copy_bytes_d2h(&mut flag, self.fault)?;
        if flag != [0; 4] {
            return Err(crate::scatter_capacity::Overflow("force transpose").into());
        }
        Ok(())
    }

    pub(crate) fn compare_records(&self, source: &Source<'_>) -> Result<()> {
        let reference = self.reference.ok_or("missing diagnostic force transpose")?;
        self.check_fault(source)?;
        let fields = Fields {
            generalized: source.output(WORLD_COUNT * DOFS)?,
            ..self.fields
        };
        let [radix, binned] = self.libraries.each_ref();
        let pinned = Scatter::prepare(
            source,
            radix,
            binned,
            RECORDS,
            fields.generalized,
            WORLD_COUNT * DOFS,
        )?;
        let args = Arguments::bind(self.topology, fields, self.fault, &pinned);
        let graph = unsafe {
            source
                .device
                .build_kernel_graph(&stages(reference, &args, [&[], &[0]]))
        }?;
        unsafe { graph.enqueue(CUstream::null()) }?;
        let compared =
            self.scatter
                .compare_records(source.device, &pinned, "Newton force transpose")?;
        self.check_fault(source)?;
        println!(
            "Newton force transpose: {compared} contribution keys and values matched pinned Warp bitwise"
        );
        Ok(())
    }
}

struct Arguments {
    seed: [Arg; 8],
    transpose: [Arg; 20],
}

impl Arguments {
    fn bind(topology: Topology, fields: Fields, fault: CUdeviceptr, scatter: &Scatter) -> Self {
        let dofs = |address| contiguous(address, 4, &[WORLD_COUNT, DOFS]);
        let rows = |address| contiguous(address, 4, &[WORLD_COUNT, ROWS]);
        let sparse = |address| contiguous(address, 4, &[WORLD_COUNT, 1, SPARSE]);
        let world = |address| contiguous(address, 4, &[WORLD_COUNT]);
        let bits = |address| contiguous(address, 1, &[WORLD_COUNT]);
        let unused = || contiguous(0, 4, &[WORLD_COUNT, DOFS]);
        let empty = || Arg::Aggregate(Box::new([0; 4]));
        Self {
            seed: [
                domain(&[WORLD_COUNT, DOFS], 1),
                world(topology.friction_count),
                rows(fields.row_force),
                dofs(topology.friction_address),
                unused(),
                world(fields.changed),
                bits(fields.done),
                dofs(fields.generalized),
            ],
            transpose: [
                domain(&[WORLD_COUNT, TILED_BLOCK as usize], 1),
                rows(topology.head),
                rows(topology.members),
                world(topology.groups),
                rows(topology.width),
                rows(topology.row_address),
                sparse(topology.column),
                sparse(topology.jacobian),
                rows(fields.row_force),
                unused(),
                Arg::Unsigned(ROWS as u32),
                world(fields.changed),
                bits(fields.done),
                dofs(fields.generalized),
                Arg::Unsigned(1),
                Arg::Unsigned(0),
                Arg::Address(fault),
                empty(),
                empty(),
                scatter.descriptor(),
            ],
        }
    }
}

fn stages<'a>(
    functions: [CUfunction; 2],
    arguments: &'a Arguments,
    parents: [&'a [usize]; 2],
) -> [CudaKernelStage<'a>; 2] {
    [
        CudaKernelStage {
            function: functions[0],
            grid: [(WORLDS * DOFS as u32).div_ceil(BLOCK), 1, 1],
            block: [BLOCK, 1, 1],
            shared_bytes: 0,
            arguments: &arguments.seed,
            predecessors: parents[0],
        },
        transpose_stage(functions[1], &arguments.transpose, parents[1]),
    ]
}

fn transpose_stage<'a>(
    function: CUfunction,
    arguments: &'a [Arg],
    predecessors: &'a [usize],
) -> CudaKernelStage<'a> {
    CudaKernelStage {
        function,
        grid: [WORLDS, 1, 1],
        block: [TILED_BLOCK, 1, 1],
        shared_bytes: TILED_SHARED,
        arguments,
        predecessors,
    }
}
