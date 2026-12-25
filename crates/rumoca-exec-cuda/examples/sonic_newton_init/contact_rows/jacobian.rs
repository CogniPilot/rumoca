// SPDX-License-Identifier: Apache-2.0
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
    let args = vec![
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
    Kernel::linear(
        source,
        module,
        "SonicContactJacobian",
        (ROWS * LANES) as u32,
        128,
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
            for (world, entries) in columns.chunks_exact_mut(SPARSE).enumerate() {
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
