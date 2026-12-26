// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the deterministic contact support count and row packing stages.

use super::{BODIES, COMPONENTS, ContactFrames, ContactRecords, GEOMS, Layout};
use crate::{
    Arg, BLOCK, CUdeviceptr, CudaGraphStage, DOFS, ROWS, Result, Routing, Source, SparseBuffers,
    iteration::Kernel, row_cells, world_count, worlds,
};

pub(crate) fn enabled(source: &Source<'_>) -> bool {
    source.root.join("contact_allocation.cubin").is_file()
}

#[derive(Clone, Copy)]
pub(crate) struct Words {
    pub(crate) word: CUdeviceptr,
    pub(crate) wide: CUdeviceptr,
}

impl Words {
    pub(super) fn blank(source: &Source<'_>, cells: usize) -> Result<Self> {
        Self::upload(source, &vec![(-1_i64).to_le_bytes(); cells])
    }

    fn upload(source: &Source<'_>, values: &[[u8; 8]]) -> Result<Self> {
        Ok(Self {
            word: source.upload_narrow(values)?,
            wide: source.upload(values, 0)?,
        })
    }
}

pub(super) struct Prefix {
    pub(super) rows: CUdeviceptr,
    pub(super) groups: CUdeviceptr,
}

pub(crate) struct GroupTables {
    pub(crate) heads: Words,
    pub(crate) widths: Words,
    pub(crate) counts: Words,
    pub(crate) friction: Words,
    pub(super) prefix: Option<Prefix>,
}

impl GroupTables {
    pub(crate) fn upload(
        source: &Source<'_>,
        routing: &Routing,
        layout: Option<&Layout>,
    ) -> Result<Option<Self>> {
        if !source.standalone && !source.root.join("jtdaj_nblock.bin").is_file() {
            return Ok(None);
        }
        if super::prefix::enabled(source) {
            return Ok(Some(Self {
                heads: Words::blank(source, row_cells())?,
                widths: Words::blank(source, row_cells())?,
                counts: Words::blank(source, world_count())?,
                friction: Words::blank(source, world_count() * DOFS)?,
                prefix: Some(Prefix {
                    rows: source.output(world_count())?,
                    groups: source.output(world_count())?,
                }),
            }));
        }
        let mut heads = source.words::<8>("jtdaj_adr", row_cells())?;
        let mut widths = source.words::<8>("jtdaj_nrow", row_cells())?;
        let mut counts = source.words::<8>("jtdaj_nblock", world_count())?;
        let prefix = layout
            .map(|layout| {
                seed_groups(
                    source,
                    routing,
                    layout,
                    &mut heads,
                    &mut widths,
                    &mut counts,
                )
            })
            .transpose()?;
        Ok(Some(Self {
            heads: Words::upload(source, &heads)?,
            widths: Words::upload(source, &widths)?,
            counts: Words::upload(source, &counts)?,
            friction: captured_friction(source, routing)?,
            prefix,
        }))
    }
}

fn captured_friction(source: &Source<'_>, routing: &Routing) -> Result<Words> {
    let mut addresses = source.words("dof_frictionadr", world_count() * DOFS)?;
    for (world, friction) in addresses.as_chunks_mut::<DOFS>().0.iter_mut().enumerate() {
        let first = i32::from_le_bytes(routing.equalities[world]) as i64;
        let count = i32::from_le_bytes(routing.frictions[world]) as i64;
        if count == 0 {
            friction.fill((-1_i64).to_le_bytes());
        } else if friction.iter().any(|&word| {
            let row = i64::from_le_bytes(word);
            row != -1 && !(first..first + count).contains(&row)
        }) {
            return Err("Newton friction coordinate points outside the friction rows".into());
        }
    }
    Words::upload(source, &addresses)
}

fn seed_groups(
    source: &Source<'_>,
    routing: &Routing,
    layout: &Layout,
    heads: &mut [[u8; 8]],
    widths: &mut [[u8; 8]],
    counts: &mut [[u8; 8]],
) -> Result<Prefix> {
    let mut rows = Vec::with_capacity(world_count());
    let mut groups = Vec::with_capacity(world_count());
    for (world, count) in counts.iter_mut().enumerate() {
        let prefix = layout.non_contact_rows(routing, world)? as i64;
        let count_value = usize::try_from(i64::from_le_bytes(*count))?;
        if count_value > ROWS {
            return Err("contact allocation group count exceeds capacity".into());
        }
        let base = world * ROWS;
        let values = &heads[base..base + count_value];
        let count_prefix = values.partition_point(|&head| i64::from_le_bytes(head) < prefix);
        if values[count_prefix..]
            .iter()
            .any(|&head| i64::from_le_bytes(head) < prefix)
        {
            return Err("non-contact groups must precede contact groups".into());
        }
        heads[base + count_prefix..base + count_value].fill((-1_i64).to_le_bytes());
        widths[base + count_prefix..base + count_value].fill((-1_i64).to_le_bytes());
        *count = (-1_i64).to_le_bytes();
        rows.push((prefix as i32).to_le_bytes());
        groups.push((count_prefix as i32).to_le_bytes());
    }
    Ok(Prefix {
        rows: source.upload(&rows, 0)?,
        groups: source.upload(&groups, 0)?,
    })
}

#[derive(Clone, Copy)]
pub(super) struct Addresses {
    pub(super) slots: CUdeviceptr,
    pub(super) rows: CUdeviceptr,
}

impl Addresses {
    pub(super) fn upload(source: &Source<'_>, routing: &Routing, layout: &Layout) -> Result<Self> {
        if enabled(source) {
            Ok(Self {
                slots: source.upload(&vec![(-1_i32).to_le_bytes(); row_cells()], 0)?,
                rows: source.upload(&vec![(-1_i32).to_le_bytes(); row_cells() * COMPONENTS], 0)?,
            })
        } else {
            Ok(Self {
                slots: source.upload(&layout.slots, 0)?,
                rows: source.upload(&layout.addresses(routing)?, 0)?,
            })
        }
    }
}

pub(super) struct Replay<'a> {
    kernels: [Kernel; 2],
    sparse: &'a SparseBuffers,
    routing: &'a Routing,
    addresses: Addresses,
}

impl<'a> Replay<'a> {
    pub(super) fn prepare(
        source: &Source<'_>,
        routing: &'a Routing,
        sparse: &'a SparseBuffers,
        frames: ContactFrames,
        addresses: Addresses,
        status: CUdeviceptr,
        contacts: ContactRecords,
    ) -> Result<Self> {
        let module = source
            .device
            .load_cubin(&source.root.join("contact_allocation.cubin"))?;
        let count = source.witness::<4>("contact_count", world_count())?;
        if count
            .iter()
            .any(|&word| u32::from_le_bytes(word) as usize > ROWS)
        {
            return Err("rigid contact allocation count exceeds capacity".into());
        }
        if !source.standalone {
            validate_geom_pairs(source, &count)?;
        }
        let count = match contacts.geometry.count {
            Some(live) => live,
            None if source.standalone => return Err("missing contact producer".into()),
            None => source.upload(&count, 0)?,
        };
        let sizes = source.output(2 * row_cells())?;
        let strided = source.strided_layout(module, "SonicStridedContactsV1")?;
        let mut sizing_args = sizing_arguments(source, frames, count, sizes, status, contacts)?;
        let mut packing_args = packing_arguments(sparse, addresses, count, sizes, status)?;
        let mut workers = ROWS as u32;
        if strided {
            workers = source.contact_budget;
            sizing_args.push(Arg::Unsigned(workers));
            packing_args.push(Arg::Unsigned(source.row_budget));
        }
        let sizing = Kernel::linear(
            source,
            module,
            "SonicContactSizes",
            workers,
            BLOCK,
            sizing_args,
            &[],
        )?;
        let (entry, cells, block) = if source.root.join("warp_contact_pack").try_exists()? {
            ("SonicPackContactRowsWarp", 32, 32)
        } else {
            ("SonicPackContactRows", 1, BLOCK)
        };
        let packing = Kernel::linear(source, module, entry, cells, block, packing_args, &[0])?;
        Ok(Self {
            kernels: [sizing, packing],
            sparse,
            routing,
            addresses,
        })
    }

    pub(super) fn stages(&self) -> Vec<CudaGraphStage<'_>> {
        self.kernels.iter().map(Kernel::stage).collect()
    }

    pub(super) fn compare(&self, source: &Source<'_>, layout: &Layout) -> Result<usize> {
        let sparse = self.sparse;
        let routing = self.routing;
        let groups = sparse.groups()?;
        let mut starts = routing.row_starts.clone();
        let mut widths = routing.entries.clone();
        let mut heads = source.words("jtdaj_adr", row_cells())?;
        let mut members = source.words("jtdaj_nrow", row_cells())?;
        let counts = source.words("jtdaj_nblock", world_count())?;
        if super::prefix::enabled(source) {
            for (world, count) in counts.iter().enumerate() {
                let base = world * ROWS;
                let inactive = base + routing.rows(world)..base + ROWS;
                starts[inactive.clone()].fill((-1_i32).to_le_bytes());
                widths[inactive].fill((-1_i64).to_le_bytes());
                let unused = base + i64::from_le_bytes(*count) as usize..base + ROWS;
                heads[unused.clone()].fill((-1_i64).to_le_bytes());
                members[unused].fill((-1_i64).to_le_bytes());
            }
        }
        for (label, buffer, expected) in [
            (
                "contact slot",
                self.addresses.slots,
                layout.slots.as_slice(),
            ),
            (
                "contact component address",
                self.addresses.rows,
                &layout.addresses(routing)?,
            ),
            ("constraint row offset", sparse.start, starts.as_slice()),
        ] {
            exact(source, label, buffer, expected)?;
        }
        let starts: Vec<_> = starts
            .iter()
            .map(|&word| i64::from(i32::from_le_bytes(word)).to_le_bytes())
            .collect();
        exact(
            source,
            "wide constraint row offset",
            sparse.start_wide,
            &starts,
        )?;
        for (label, table, expected) in [
            (
                "constraint width",
                Words {
                    word: sparse.width_word,
                    wide: sparse.width,
                },
                widths,
            ),
            (
                "active constraint count",
                Words {
                    word: sparse.active_word,
                    wide: sparse.active,
                },
                routing.active.clone(),
            ),
            ("group address", groups.heads, heads),
            ("group width", groups.widths, members),
            ("group count", groups.counts, counts),
        ] {
            let narrow: Vec<_> = expected
                .iter()
                .map(|&word| (i64::from_le_bytes(word) as i32).to_le_bytes())
                .collect();
            exact(source, label, table.word, &narrow)?;
            exact(source, label, table.wide, &expected)?;
        }
        let active = (0..row_cells())
            .filter(|&index| layout.active(index))
            .count();
        println!("Contact allocation: {active} rigid contact rows matched exactly");
        Ok(active)
    }
}

fn validate_geom_pairs(source: &Source<'_>, counts: &[[u8; 4]]) -> Result<()> {
    let geoms = source.words::<4>("contact_geom", row_cells() * 2)?;
    let flags = source.words::<4>("contact_type", row_cells())?;
    for (world, &count) in counts.iter().enumerate() {
        let start = world * ROWS;
        let end = start + u32::from_le_bytes(count) as usize;
        for contact in start..end {
            if i32::from_le_bytes(flags[contact]) & 1 != 0
                && geoms[2 * contact..2 * contact + 2]
                    .iter()
                    .any(|&word| u32::from_le_bytes(word) as usize >= GEOMS)
            {
                return Err(format!("invalid constraint contact geometry in world {world}").into());
            }
        }
    }
    Ok(())
}

fn sizing_arguments(
    source: &Source<'_>,
    frames: ContactFrames,
    count: CUdeviceptr,
    sizes: CUdeviceptr,
    status: CUdeviceptr,
    contacts: ContactRecords,
) -> Result<Vec<Arg>> {
    use Arg::Address;
    let parent: Vec<_> = source
        .words::<4>("dof_parentid", DOFS)?
        .into_iter()
        .map(|word| i64::from(i32::from_le_bytes(word)).to_le_bytes())
        .collect();
    let field = |name, cells| source.field::<4>(name, cells);
    let material = contacts.material;
    Ok(vec![
        Address(count),
        Address(material.flags),
        Address(material.dimension),
        Address(contacts.geometry.distance),
        Address(material.margin),
        Address(material.geom),
        field("contact_geom_body", GEOMS)?,
        field("contact_body_weld", BODIES)?,
        Address(frames.dof_count),
        Address(frames.dof_start),
        Address(source.upload(&parent, 0)?),
        Address(sizes),
        Address(status),
        Arg::Unsigned(worlds()),
    ])
}

fn packing_arguments(
    sparse: &SparseBuffers,
    addresses: Addresses,
    count: CUdeviceptr,
    sizes: CUdeviceptr,
    status: CUdeviceptr,
) -> Result<Vec<Arg>> {
    use Arg::Address;
    let groups = sparse.groups()?;
    let prefix = groups
        .prefix
        .as_ref()
        .ok_or("contact row allocator requires non-contact group seeds")?;
    Ok(vec![
        Address(count),
        Address(sizes),
        Address(prefix.rows),
        Address(prefix.groups),
        Address(addresses.slots),
        Address(addresses.rows),
        Address(sparse.start),
        Address(sparse.start_wide),
        Address(sparse.width_word),
        Address(sparse.width),
        Address(sparse.active_word),
        Address(sparse.active),
        Address(groups.heads.word),
        Address(groups.heads.wide),
        Address(groups.widths.word),
        Address(groups.widths.wide),
        Address(groups.counts.word),
        Address(groups.counts.wide),
        Address(status),
        Arg::Unsigned(worlds()),
    ])
}

pub(super) fn exact<const N: usize>(
    source: &Source<'_>,
    label: &str,
    buffer: CUdeviceptr,
    expected: &[[u8; N]],
) -> Result<()> {
    let mut actual = vec![0; expected.len() * N];
    source.device.copy_bytes_d2h(&mut actual, buffer)?;
    if let Some((index, (candidate, expected))) = actual
        .as_chunks::<N>()
        .0
        .iter()
        .zip(expected)
        .enumerate()
        .find(|(_, (a, b))| a != b)
    {
        return Err(format!(
            "{label} ({N}-byte) at cell {index}: expected {expected:02x?}, got {candidate:02x?}"
        )
        .into());
    }
    Ok(())
}
