// SPDX-License-Identifier: Apache-2.0
// Contact launch budget follows MuJoCo Warp 4.1.0, constraint.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.

//! Bind live contact coefficients to the resident Newton sparse matrix.

use super::{BODIES, ContactFrames, ContactRecords, GEOMS, LANES};
use crate::{
    Arg, CUdeviceptr, CUmodule, DOFS, ROWS, Result, SPARSE, Source, SparseBuffers, compare,
    iteration::Kernel, world_count, worlds,
};

pub(crate) fn enabled(source: &Source<'_>) -> bool {
    source.root.join("contact_jacobian.cubin").is_file()
}

fn contact_teams(worlds: u32, budget: u32, sms: u32) -> Option<u32> {
    let allocated = worlds.checked_mul(budget)?;
    // Pitched data needs at least one team per world on small devices.
    let teams = allocated.min(sms.checked_mul(1024)?.max(worlds));
    (worlds > 0 && sms > 0 && teams >= worlds && teams <= u32::MAX / LANES as u32).then_some(teams)
}

#[test]
fn contact_grid_covers_uneven_worlds_and_partial_waves() {
    assert_eq!(contact_teams(256, 48, 82), Some(12_288));
    assert_eq!(contact_teams(8192, 48, 82), Some(83_968));
    assert_eq!(contact_teams(8192, 48, 4), Some(8192));
    assert_eq!(contact_teams(8192, 48, 0), None);
    assert_eq!(contact_teams(0, 48, 82), None);
    assert_eq!(contact_teams(u32::MAX, 48, 82), None);
    for worlds in [4, 257, 8192] {
        let teams = contact_teams(worlds, 48, 82).unwrap();
        let mut visits = vec![0_u8; worlds as usize * ROWS];
        for team in 0..teams {
            let world = team % worlds;
            let stride = 1 + (teams - world - 1) / worlds;
            let count = (world * 73) % (ROWS as u32 + 1);
            for contact in (team / worlds..count).step_by(stride as usize) {
                visits[world as usize * ROWS + contact as usize] += 1;
            }
        }
        for (world, hits) in visits.chunks_exact(ROWS).enumerate() {
            let count = world * 73 % (ROWS + 1);
            assert!(hits[..count].iter().all(|&n| n == 1));
            assert!(hits[count..].iter().all(|&n| n == 0));
        }
    }
}

pub(super) struct Inputs<'a> {
    pub(super) sparse: &'a SparseBuffers,
    pub(super) addresses: CUdeviceptr,
    pub(super) speed: CUdeviceptr,
    pub(super) status: CUdeviceptr,
    pub(super) records: Arg,
    pub(super) contacts: ContactRecords,
}

impl Inputs<'_> {
    pub(super) fn velocity(&self, source: &Source<'_>, module: CUmodule) -> Result<Kernel> {
        let sparse = self.sparse;
        Kernel::linear(
            source,
            module,
            "SonicContactVelocity",
            (ROWS * LANES) as u32,
            128,
            vec![
                Arg::Address(self.addresses),
                Arg::Address(sparse.start),
                Arg::Address(sparse.width),
                Arg::Address(sparse.columns),
                Arg::Address(sparse.jacobian),
                Arg::Address(self.speed),
                Arg::Address(self.status),
                self.records.clone(),
                Arg::Unsigned(worlds()),
            ],
            &[0],
        )
    }
}

pub(super) fn bind(
    source: &Source<'_>,
    input: &Inputs<'_>,
    frames: ContactFrames,
) -> Result<Kernel> {
    use Arg::Address;
    validate_topology(source)?;
    let sparse = input.sparse;
    let module = source
        .device
        .load_cubin(&source.root.join("contact_jacobian.cubin"))?;
    let field = |name, cells| source.field::<4>(name, cells);
    let mut args = vec![
        Address(input.addresses),
        Address(sparse.start),
        Address(sparse.width),
        Address(frames.roots),
        field("contact_body_weld", BODIES)?,
        Address(frames.dof_count),
        Address(frames.dof_start),
        Address(frames.dof_parent),
        field("contact_geom_body", GEOMS)?,
        Address(input.contacts.material.geom),
        Address(input.contacts.material.dimension),
        Address(input.contacts.geometry.position),
        Address(input.contacts.geometry.frame),
        Address(input.contacts.material.friction),
        Address(frames.centers),
        Address(frames.axes),
        Address(input.speed),
        Address(sparse.columns),
        Address(sparse.columns_word),
        Address(sparse.jacobian),
        Address(input.status),
        input.records.clone(),
        Arg::Unsigned(worlds()),
    ];
    let mut teams = worlds() * ROWS as u32;
    if source.strided_layout(module, "SonicContactTeamsV1")? {
        let count = input.contacts.geometry.count;
        if count.is_some() && crate::resident_limits::config().mjlab_live_worlds.is_some() {
            teams = contact_teams(
                worlds(),
                source.contact_budget,
                source.device.multiprocessor_count()?,
            )
            .ok_or("invalid sparse contact launch budget")?;
            println!("Live MJLab contact Jacobian {teams} teams of {LANES}");
        }
        args.extend([Address(count.unwrap_or(0)), Arg::Unsigned(teams)]);
    }
    Kernel::bind(
        source,
        module,
        "SonicContactJacobian",
        ([(teams * LANES as u32).div_ceil(128), 1, 1], [128, 1, 1], 0),
        args,
        &[0],
    )
}

fn validate_topology(source: &Source<'_>) -> Result<()> {
    for name in ["contact_body_weld", "body_rootid"] {
        if source
            .words::<4>(name, BODIES)?
            .into_iter()
            .any(|word| u32::from_le_bytes(word) as usize >= BODIES)
        {
            return Err(format!("invalid contact body map {name}").into());
        }
    }
    let starts = source.words::<4>("body_dofadr", BODIES)?;
    let counts = source.words::<4>("body_dofnum", BODIES)?;
    for (start, count) in starts.into_iter().zip(counts) {
        let start = i64::from(i32::from_le_bytes(start));
        let count = i64::from(i32::from_le_bytes(count));
        if count < 0
            || !(-1..=DOFS as i64).contains(&start)
            || (count > 0 && (start < 0 || start + count > DOFS as i64))
        {
            return Err("invalid contact body DOF range".into());
        }
    }
    let parents = source.words::<4>("dof_parentid", DOFS)?;
    for (index, word) in parents.into_iter().enumerate() {
        if !(-1..index as i32).contains(&i32::from_le_bytes(word)) {
            return Err("invalid contact DOF parent order".into());
        }
    }
    Ok(())
}

pub(super) struct Outputs {
    jacobian: CUdeviceptr,
    columns: CUdeviceptr,
    columns_word: CUdeviceptr,
    active: usize,
    lengths: Option<Vec<usize>>,
}

fn packed_length(routing: &crate::Routing, world: usize) -> Result<usize> {
    let base = world * ROWS;
    let mut length = 0;
    for row in base..base + routing.rows(world) {
        if i32::from_le_bytes(routing.row_starts[row]) as usize != length {
            return Err("expected a contiguous sparse constraint prefix".into());
        }
        length += i64::from_le_bytes(routing.entries[row]) as usize;
    }
    Ok(length)
}

impl Outputs {
    pub(super) fn new(
        sparse: &SparseBuffers,
        routing: &crate::Routing,
        layout: &super::Layout,
    ) -> Result<Self> {
        let active = layout.jacobian_ranges(routing).map(|row| row.len()).sum();
        let lengths = if layout.live_prefix {
            Some(
                (0..world_count())
                    .map(|world| packed_length(routing, world))
                    .collect::<Result<Vec<_>>>()?,
            )
        } else {
            None
        };
        Ok(Self {
            jacobian: sparse.jacobian,
            columns: sparse.columns,
            columns_word: sparse.columns_word,
            active,
            lengths,
        })
    }

    pub(super) fn compare(&self, source: &Source<'_>) -> Result<usize> {
        let lengths = self.lengths.as_ref();
        let count = compare(source, "J", self.jacobian, SPARSE, |world| {
            lengths.map_or(SPARSE, |n| n[world])
        })?;
        let mut columns = source.words::<8>("J_colind", world_count() * SPARSE)?;
        if let Some(lengths) = lengths {
            for (world, entries) in columns.as_chunks_mut::<SPARSE>().0.iter_mut().enumerate() {
                entries[lengths[world]..].fill((-1_i64).to_le_bytes());
            }
            println!("Constraint Jacobian: {count} active coefficients and column indices");
        }
        compare_columns(source, self.columns, columns.iter().copied())?;
        let words = columns
            .iter()
            .map(|&word| (i64::from_le_bytes(word) as i32).to_le_bytes());
        compare_columns(source, self.columns_word, words)?;
        println!(
            "Contact Jacobian: {} coefficients and column indices matched bitwise",
            self.active
        );
        Ok(2 * if lengths.is_some() {
            count
        } else {
            self.active
        })
    }
}

fn compare_columns<const WIDTH: usize>(
    source: &Source<'_>,
    address: CUdeviceptr,
    expected: impl ExactSizeIterator<Item = [u8; WIDTH]>,
) -> Result<()> {
    let mut bytes = vec![0; expected.len() * WIDTH];
    source.device.copy_bytes_d2h(&mut bytes, address)?;
    for (index, (&actual, expected)) in bytes
        .as_chunks::<WIDTH>()
        .0
        .iter()
        .zip(expected)
        .enumerate()
    {
        if actual != expected {
            return Err(format!("contact Jacobian column ({WIDTH} bytes) sample {}, cell {}: expected {expected:02x?}, got {actual:02x?}", index / SPARSE, index % SPARSE).into());
        }
    }
    Ok(())
}
