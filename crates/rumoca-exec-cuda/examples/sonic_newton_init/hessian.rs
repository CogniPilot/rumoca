//! Produce a resident Newton matrix with the reference sector and group ownership.

#[path = "hessian/incremental.rs"]
pub(super) mod incremental;
#[path = "hessian/scatter.rs"]
pub(super) mod scatter;

use self::scatter::Scatter;
use super::{
    Arg, BLOCK, CUdeviceptr, CUmodule, CudaKernelStage, DOFS, MASS, ROWS, Result, Routing, Source,
    SparseBuffers, State, WORLDS, compare_cells,
    gradient::Groups,
    warp_abi::{contiguous, domain},
};
use std::{ffi::OsString, path::Path};

pub(super) const PADDED: usize = 64;
pub(super) const MATRIX: usize = PADDED * PADDED;
const SECTOR: u32 = 8;
const WARP: u32 = 32;
// The pinned model has at most 23 nonzeros in a row.
const MAX_SUPPORT: u32 = 23;
const RECORDS_PER_THREAD: u32 = (MAX_SUPPORT * (MAX_SUPPORT + 1) / 2).div_ceil(WARP);

fn initial_slots(source: &Source<'_>) -> Result<u32> {
    if !source.root.join("initial_hessian_slots.bin").try_exists()? {
        if WORLDS as usize == crate::rollout::STEPS {
            // The original 24-system reference used every group slot.
            return Ok(ROWS as u32);
        }
        return Err("missing initial Hessian launch capacity".into());
    }
    let slots = i64::from_le_bytes(source.words("initial_hessian_slots", 1)?[0]);
    if !(1..=ROWS as i64).contains(&slots) {
        return Err("invalid initial Hessian launch capacity".into());
    }
    Ok(slots as u32)
}

pub(super) struct Replay {
    module: CUmodule,
    slots: u32,
    pub(super) matrix: CUdeviceptr,
    fault: CUdeviceptr,
    arguments: [Vec<Arg>; 2],
    pub(super) scatter: Scatter,
    scatter_artifacts: [OsString; 2],
}

pub(super) struct Artifacts {
    cubin: OsString,
    radix: OsString,
    binned: OsString,
}

impl Artifacts {
    pub(super) fn parse(
        cubin: OsString,
        args: &mut impl Iterator<Item = OsString>,
    ) -> Result<Self> {
        let radix = args.next().ok_or("missing Newton Hessian radix build")?;
        let binned = args.next().ok_or("missing Newton Hessian binned build")?;
        Ok(Self {
            cubin,
            radix,
            binned,
        })
    }
}

impl Replay {
    pub(super) fn scatter_artifacts(&self) -> [&Path; 2] {
        self.scatter_artifacts.each_ref().map(Path::new)
    }

    pub(super) fn prepare(
        source: &Source<'_>,
        artifacts: &Artifacts,
        routing: &Routing,
        sparse: &SparseBuffers,
        state: &State,
        groups: &Groups,
    ) -> Result<Self> {
        let worlds = WORLDS as usize;
        let matrix = source.output(worlds * MATRIX)?;
        let fault = source.upload(&[0_u32.to_le_bytes()], 0)?;
        let slots = initial_slots(source)?;
        let groups_per_lane = ROWS.div_ceil(slots as usize);
        let records = worlds * (slots * WARP * RECORDS_PER_THREAD) as usize * groups_per_lane;
        let scatter = Scatter::prepare(
            source,
            Path::new(&artifacts.radix),
            Path::new(&artifacts.binned),
            source.capacities.hessian(records),
            matrix,
            worlds * MATRIX,
        )?;
        let done: Vec<_> = (0..worlds)
            .map(|world| [u8::from(routing.initially_done(world))])
            .collect();
        let done = source.upload(&done, 0)?;
        let buffers = Inputs {
            sparse,
            state,
            matrix,
            done,
        };
        let seed = seed_arguments(source, routing, &buffers)?;
        let mut contributions = group_arguments(routing, groups, &buffers, slots)?;
        contributions.extend([
            Arg::Unsigned(1),
            Arg::Unsigned(0),
            Arg::Address(fault),
            empty_scatter(),
            empty_scatter(),
            scatter.descriptor(),
        ]);
        Ok(Self {
            module: source.device.load_cubin(Path::new(&artifacts.cubin))?,
            slots,
            matrix,
            fault,
            arguments: [seed, contributions],
            scatter,
            scatter_artifacts: [artifacts.radix.clone(), artifacts.binned.clone()],
        })
    }

    pub(super) fn stages(&self, source: &Source<'_>) -> Result<Vec<CudaKernelStage<'_>>> {
        let nodes = [
            ("sonic_newton_hessian_seed", PADDED as u32 * SECTOR, BLOCK),
            ("sonic_newton_hessian_groups", self.slots * WARP, 128),
        ];
        self.arguments
            .iter()
            .zip(nodes)
            .map(|(arguments, (entry, threads, block))| {
                Ok(CudaKernelStage {
                    function: source.device.get_function(self.module, entry)?,
                    grid: [(WORLDS * threads).div_ceil(block), 1, 1],
                    block: [block, 1, 1],
                    shared_bytes: 0,
                    arguments,
                    predecessors: &[3],
                })
            })
            .collect()
    }

    pub(super) fn publish(&self, device: &super::CudaDriver) -> Result<()> {
        self.scatter.enqueue(device, crate::CUstream::null())
    }

    pub(crate) fn check_fault(&self, source: &Source<'_>) -> Result<()> {
        let mut fault = [0; 4];
        source.device.copy_bytes_d2h(&mut fault, self.fault)?;
        if i32::from_le_bytes(fault) == 1 {
            return Err(crate::scatter_capacity::Overflow("initial Hessian").into());
        }
        if fault != [0; 4] {
            return Err(format!(
                "Newton Hessian scatter failed (status {})",
                i32::from_le_bytes(fault)
            )
            .into());
        }
        Ok(())
    }

    pub(super) fn compare(&self, source: &Source<'_>, routing: &Routing) -> Result<usize> {
        self.check_fault(source)?;
        self.scatter.report_record_count(source.device)?;
        compare_cells(source, "initial_h", self.matrix, MATRIX, |world, cell| {
            let row = cell / PADDED;
            let first_written_column = row / SECTOR as usize * SECTOR as usize;
            routing.rows(world) > 0 && cell % PADDED >= first_written_column
        })
    }
}

struct Inputs<'a> {
    sparse: &'a SparseBuffers,
    state: &'a State,
    matrix: CUdeviceptr,
    done: CUdeviceptr,
}

fn empty_tensor() -> Arg {
    contiguous(0, 4, &[])
}

fn empty_scatter() -> Arg {
    Arg::Aggregate(Box::new([0; 4]))
}

fn seed_arguments(
    source: &Source<'_>,
    routing: &Routing,
    buffers: &Inputs<'_>,
) -> Result<Vec<Arg>> {
    let worlds = WORLDS as usize;
    let mut mass_indices = source.words::<4>("mass_tile_indices", DOFS * DOFS)?;
    for index in &mut mass_indices {
        match i32::from_le_bytes(*index) {
            index_value if index_value == MASS as i32 => *index = (-1_i32).to_le_bytes(),
            index_value if (-1..MASS as i32).contains(&index_value) => (),
            _ => return Err("invalid packed mass index for Newton Hessian".into()),
        }
    }
    Ok(vec![
        domain(&[worlds, PADDED, SECTOR as usize], 1),
        Arg::Unsigned(DOFS as u32),
        contiguous(source.upload(&mass_indices, 0)?, 4, &[DOFS, DOFS]),
        contiguous(routing.counts.frictions, 4, &[worlds]),
        contiguous(buffers.state.mass_matrix, 4, &[worlds, MASS]),
        contiguous(buffers.state.rows.diagonal, 4, &[worlds, ROWS]),
        contiguous(buffers.state.row_state, 4, &[worlds, ROWS]),
        contiguous(buffers.sparse.groups()?.friction.word, 4, &[worlds, DOFS]),
        empty_tensor(),
        contiguous(buffers.done, 1, &[worlds]),
        contiguous(buffers.matrix, 4, &[worlds, PADDED, PADDED]),
    ])
}

fn group_arguments(
    routing: &Routing,
    groups: &Groups,
    buffers: &Inputs<'_>,
    slots: u32,
) -> Result<Vec<Arg>> {
    let worlds = WORLDS as usize;
    for (world, &count) in groups.counts.iter().enumerate() {
        for &head in &groups.heads[world * ROWS..world * ROWS + i64::from_le_bytes(count) as usize]
        {
            let width = routing.entries[world * ROWS + i64::from_le_bytes(head) as usize];
            if i64::from_le_bytes(width) > MAX_SUPPORT as i64 {
                return Err("Hessian support exceeds the pinned reference capacity".into());
            }
        }
    }
    let tables = buffers.sparse.groups()?;
    Ok(vec![
        domain(&[worlds, slots as usize, WARP as usize], 1),
        empty_tensor(),
        empty_tensor(),
        empty_tensor(),
        empty_tensor(),
        contiguous(tables.heads.word, 4, &[worlds, ROWS]),
        contiguous(tables.widths.word, 4, &[worlds, ROWS]),
        contiguous(tables.counts.word, 4, &[worlds]),
        contiguous(buffers.sparse.width_word, 4, &[worlds, ROWS]),
        contiguous(buffers.sparse.start, 4, &[worlds, ROWS]),
        contiguous(buffers.sparse.columns_word, 4, &[worlds, 1, super::SPARSE]),
        contiguous(buffers.sparse.jacobian, 4, &[worlds, 1, super::SPARSE]),
        contiguous(buffers.state.rows.diagonal, 4, &[worlds, ROWS]),
        contiguous(buffers.state.row_state, 4, &[worlds, ROWS]),
        empty_tensor(),
        empty_tensor(),
        contiguous(buffers.done, 1, &[worlds]),
        Arg::Unsigned(slots),
        contiguous(buffers.matrix, 4, &[worlds, PADDED, PADDED]),
    ])
}
