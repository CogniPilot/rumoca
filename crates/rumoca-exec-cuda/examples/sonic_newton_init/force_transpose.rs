// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind sparse JTDAJ blocks to the deterministic generalized-force scatter.

use crate::{
    Arg, BLOCK, CUdeviceptr, CUstream, CudaGraphStage, CudaKernelStage, DOFS, ROWS, Result,
    Routing, SPARSE, Source, SparseBuffers,
    hessian::scatter::Scatter,
    iteration::{Kernel, Ownership},
    warp_abi::{contiguous, domain},
    world_count,
};
use rumoca_exec_cuda::CUfunction;
use std::path::{Path, PathBuf};

const MAX_COLUMNS: usize = 23;
const TRANSPOSE: &str = "sonic_newton_force_transpose";

#[derive(Clone, Copy)]
struct Tile(u32);

impl Tile {
    fn read(source: &Source<'_>) -> Result<Self> {
        // Archived runs without a probe and the diagnostic Warp cubin use the full tile.
        let path = source.root.join("force_transpose_threads.bin");
        if !source.standalone || !path.try_exists()? {
            return Ok(Self(ROWS as u32));
        }
        Self::checked(i64::from_le_bytes(
            source.words("force_transpose_threads", 1)?[0],
        ))
    }

    fn checked(threads: i64) -> Result<Self> {
        // The prefix scan assumes full warps. Each pass covers at most ROWS groups.
        if !(32..=ROWS as i64).contains(&threads) || threads % 32 != 0 {
            return Err(format!("invalid force transpose block width {threads}").into());
        }
        Ok(Self(threads as u32))
    }

    fn domain(self) -> Arg {
        domain(&[world_count(), self.0 as usize], 1)
    }

    fn shared_bytes(self) -> u32 {
        // Each lane holds one inclusive prefix and the three group coordinates.
        self.0 * size_of::<[i32; 4]>() as u32
    }

    fn records(self) -> usize {
        // Warp budgets a full set of columns per lane even in the final partial pass.
        world_count() * ROWS.next_multiple_of(self.0 as usize) * MAX_COLUMNS
    }
}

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
        let tile = Tile::read(source)?;
        let generated = source
            .device
            .load_cubin(&source.root.join("force_transpose.cubin"))?;
        let tile = Tile(Ownership::Row.live_width(
            source,
            generated,
            TRANSPOSE,
            tile.0,
            tile.0,
            tile.shared_bytes(),
        )?);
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
        let scatter = Scatter::prepare_producer(
            source,
            generated,
            radix,
            binned,
            source.capacities.transpose(tile.records()),
            fields.generalized,
            world_count() * DOFS,
        )?;
        let fault = source.upload(&[0_i32.to_le_bytes()], 0)?;
        Ok(Self {
            functions: [
                source
                    .device
                    .get_function(generated, "sonic_newton_force_seed")?,
                source.device.get_function(generated, TRANSPOSE)?,
            ],
            arguments: Arguments::bind(tile, topology, fields, fault, &scatter),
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
        let args = Arguments::bind(
            self.arguments.tile,
            self.topology,
            fields,
            self.fault,
            &self.scatter,
        );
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
        if i32::from_le_bytes(flag) == 4 {
            return Err("invalid destination or nonfinite force contribution".into());
        }
        if flag != [0; 4] {
            return Err(crate::scatter_capacity::Overflow("force transpose").into());
        }
        Ok(())
    }

    pub(crate) fn compare_records(&self, source: &Source<'_>) -> Result<()> {
        let reference = self.reference.ok_or("missing diagnostic force transpose")?;
        self.check_fault(source)?;
        let fields = Fields {
            generalized: source.output(world_count() * DOFS)?,
            ..self.fields
        };
        let [radix, binned] = self.libraries.each_ref();
        let pinned = Scatter::prepare(
            source,
            radix,
            binned,
            self.arguments.tile.records(),
            fields.generalized,
            world_count() * DOFS,
        )?;
        let args = Arguments::bind(
            self.arguments.tile,
            self.topology,
            fields,
            self.fault,
            &pinned,
        );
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
    tile: Tile,
    seed: [Arg; 8],
    transpose: [Arg; 20],
}

impl Arguments {
    fn bind(
        tile: Tile,
        topology: Topology,
        fields: Fields,
        fault: CUdeviceptr,
        scatter: &Scatter,
    ) -> Self {
        let dofs = |address| contiguous(address, 4, &[world_count(), DOFS]);
        let rows = |address| contiguous(address, 4, &[world_count(), ROWS]);
        let sparse = |address| contiguous(address, 4, &[world_count(), 1, SPARSE]);
        let world = |address| contiguous(address, 4, &[world_count()]);
        let bits = |address| contiguous(address, 1, &[world_count()]);
        let unused = || contiguous(0, 4, &[world_count(), DOFS]);
        let empty = || Arg::Aggregate(Box::new([0; 4]));
        Self {
            tile,
            seed: [
                domain(&[world_count(), DOFS], 1),
                world(topology.friction_count),
                rows(fields.row_force),
                dofs(topology.friction_address),
                unused(),
                world(fields.changed),
                bits(fields.done),
                dofs(fields.generalized),
            ],
            transpose: [
                tile.domain(),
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
            grid: [(crate::worlds() * DOFS as u32).div_ceil(BLOCK), 1, 1],
            block: [BLOCK, 1, 1],
            shared_bytes: 0,
            arguments: &arguments.seed,
            predecessors: parents[0],
        },
        transpose_stage(functions[1], arguments, parents[1]),
    ]
}

fn transpose_stage<'a>(
    function: CUfunction,
    arguments: &'a Arguments,
    predecessors: &'a [usize],
) -> CudaKernelStage<'a> {
    CudaKernelStage {
        function,
        grid: [crate::worlds(), 1, 1],
        block: [arguments.tile.0, 1, 1],
        shared_bytes: arguments.tile.shared_bytes(),
        arguments: &arguments.transpose,
        predecessors,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn force_transpose_tile_tracks_the_launch_domain_and_prefix_workspace() -> Result<()> {
        for (threads, bytes, rows) in [(448, 7168, 448), (192, 3072, 576), (32, 512, 448)] {
            let tile = Tile::checked(threads)?;
            assert_eq!(tile.shared_bytes(), bytes);
            assert_eq!(tile.records(), world_count() * rows * MAX_COLUMNS);
            let Arg::Aggregate(words) = tile.domain() else {
                panic!("expected Warp launch domain");
            };
            let width = threads as u64;
            let worlds = u64::from(crate::worlds());
            assert_eq!(&*words, &[worlds | (width << 32), worlds * width, 1]);
        }
        for threads in [-32, 0, 31, 33, 193, 480, i64::MAX] {
            assert!(Tile::checked(threads).is_err());
        }
        Ok(())
    }
}
