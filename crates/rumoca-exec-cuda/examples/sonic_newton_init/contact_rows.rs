// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Regenerate rigid contact row parameters before Newton initialization.

use crate::collision::{ContactGeometry, Material};
use crate::{
    Arg, BLOCK, CUdeviceptr, CUstream, CudaGraphStage, ROWS, Result, Routing, SPARSE, Source,
    SparseBuffers, State, UNWRITTEN, compare, compare_cells,
    dynamics::ContactFrames,
    hessian::scatter::Scatter,
    iteration::{Kernel, Ownership},
    row_cells, world_count, worlds,
};
use std::{ops::Range, path::Path};

pub(crate) mod allocation;
mod jacobian;
pub(crate) mod prefix;
pub(crate) use jacobian::enabled as live_jacobian;

const BODIES: usize = 47;
const GEOMS: usize = 66;
const LANES: usize = 8;
const COMPONENTS: usize = 4;
const CONTACT_ROWS: &str = "SonicContactRows";

pub(crate) struct Layout {
    live_prefix: bool,
    slots: Vec<[u8; 4]>,
    limits: Vec<[u8; 4]>,
    stride: u32,
    records: u32,
}

impl Layout {
    pub(crate) fn read(source: &Source<'_>, routing: &Routing) -> Result<Option<Self>> {
        if !source.root.join("contact_rows.cubin").is_file() {
            return Ok(None);
        }
        let stride = u32::from_le_bytes(source.words("contact_stride", 1)?[0]);
        if !(1..=ROWS as u32).contains(&stride) {
            return Err("invalid contact row launch stride".into());
        }
        let mut layout = Self {
            live_prefix: prefix::enabled(source),
            slots: source.witness("contact_slots", row_cells())?,
            limits: source.witness("nl", world_count())?,
            stride: stride.min(source.row_budget),
            records: 0,
        };
        if source.standalone {
            return Ok(Some(layout));
        }
        layout.validate(source, routing)?;
        layout.records = routing
            .entries
            .iter()
            .enumerate()
            .filter(|&(index, _)| layout.active(index))
            .map(|(_, &width)| i64::from_le_bytes(width).min(LANES as i64) as u32)
            .sum();
        Ok(Some(layout))
    }

    fn validate(&self, source: &Source<'_>, routing: &Routing) -> Result<()> {
        let geoms = source.words::<4>("contact_geom", row_cells() * 2)?;
        let geom_body = source.words::<4>("contact_geom_body", GEOMS)?;
        if geom_body
            .iter()
            .any(|&word| u32::from_le_bytes(word) as usize >= BODIES)
        {
            return Err("invalid rigid contact geometry body".into());
        }
        for (world, slots) in self.slots.as_chunks::<ROWS>().0.iter().enumerate() {
            let first = self.non_contact_rows(routing, world)?;
            let last = routing.rows(world);
            if first > last || i32::from_le_bytes(self.limits[world]) < 0 {
                return Err("invalid rigid contact row range".into());
            }
            validate_slots(world, slots, first..last, &geoms)?;
            if live_jacobian(source) {
                validate_packing(routing, world, last)?;
            }
        }
        Ok(())
    }

    fn non_contact_rows(&self, routing: &Routing, world: usize) -> Result<usize> {
        let first = i64::from(i32::from_le_bytes(routing.equalities[world]))
            + i64::from(i32::from_le_bytes(routing.frictions[world]))
            + i64::from(i32::from_le_bytes(self.limits[world]));
        Ok(usize::try_from(first)?)
    }

    fn active(&self, index: usize) -> bool {
        i32::from_le_bytes(self.slots[index]) >= 0
    }

    fn addresses(&self, routing: &Routing) -> Result<Vec<[u8; 4]>> {
        let mut addresses = vec![[-1_i32; COMPONENTS]; row_cells()];
        for (index, &slot) in self.slots.iter().enumerate() {
            let slot = i32::from_le_bytes(slot);
            if slot < 0 {
                continue;
            }
            let contact = index / ROWS * ROWS + slot as usize;
            let first = addresses[contact][0];
            if first >= 0
                && routing.entries[index / ROWS * ROWS + first as usize] != routing.entries[index]
            {
                return Err("contact rows have inconsistent sparse widths".into());
            }
            let row = addresses[contact]
                .iter_mut()
                .find(|row| **row < 0)
                .ok_or("rigid contact exceeds the pinned row count")?;
            *row = (index % ROWS) as i32;
        }
        Ok(addresses
            .into_iter()
            .flatten()
            .map(i32::to_le_bytes)
            .collect())
    }

    fn seed(&self, words: &mut [[u8; 4]]) {
        for (index, value) in words.iter_mut().enumerate() {
            if self.active(index) {
                *value = UNWRITTEN.to_le_bytes();
            }
        }
    }

    fn jacobian_ranges<'a>(
        &'a self,
        routing: &'a Routing,
    ) -> impl Iterator<Item = Range<usize>> + 'a {
        routing
            .row_starts
            .iter()
            .zip(&routing.entries)
            .enumerate()
            .filter(|&(index, _)| self.active(index))
            .map(|(index, (&start, &width))| {
                let start = index / ROWS * SPARSE + i32::from_le_bytes(start) as usize;
                start..start + i64::from_le_bytes(width) as usize
            })
    }

    pub(crate) fn seed_jacobian(
        &self,
        routing: &Routing,
        jacobian: &mut [[u8; 4]],
        columns: &mut [[u8; 8]],
    ) {
        for row in self.jacobian_ranges(routing) {
            jacobian[row.clone()].fill(UNWRITTEN.to_le_bytes());
            columns[row].fill((-1_i64).to_le_bytes());
        }
    }

    pub(crate) fn seed_allocation(&self, starts: &mut [[u8; 4]], widths: &mut [[u8; 8]]) {
        for (index, (start, width)) in starts.iter_mut().zip(widths).enumerate() {
            if self.active(index) {
                *start = (-1_i32).to_le_bytes();
                *width = (-1_i64).to_le_bytes();
            }
        }
    }
}

fn validate_packing(routing: &Routing, world: usize, rows: usize) -> Result<()> {
    let mut occupied = [false; SPARSE];
    for row in world * ROWS..world * ROWS + rows {
        let start = i32::from_le_bytes(routing.row_starts[row]) as usize;
        let width = i64::from_le_bytes(routing.entries[row]) as usize;
        let slots = &mut occupied[start..start + width];
        if slots.contains(&true) {
            return Err(format!("overlapping writable sparse rows in world {world}").into());
        }
        slots.fill(true);
    }
    Ok(())
}

fn validate_slots(
    world: usize,
    slots: &[[u8; 4]],
    active: std::ops::Range<usize>,
    geoms: &[[u8; 4]],
) -> Result<()> {
    for (row, &slot) in slots.iter().enumerate() {
        let slot = i32::from_le_bytes(slot);
        if !active.contains(&row) && slot == -1 {
            continue;
        }
        if !active.contains(&row) || !(0..ROWS as i32).contains(&slot) {
            return Err(format!("invalid rigid contact slot for world {world}, row {row}").into());
        }
        let pair = 2 * (world * ROWS + slot as usize);
        if geoms[pair..pair + 2]
            .iter()
            .any(|&word| u32::from_le_bytes(word) as usize >= GEOMS)
        {
            return Err(
                format!("invalid rigid contact geometry for world {world}, row {row}").into(),
            );
        }
    }
    Ok(())
}

pub(crate) struct Parameters {
    pub(crate) diagonal: CUdeviceptr,
    pub(crate) reference: CUdeviceptr,
    pub(crate) friction: CUdeviceptr,
    pub(crate) kind: CUdeviceptr,
}

impl Parameters {
    pub(crate) fn upload(source: &Source<'_>, layout: Option<&Layout>) -> Result<Self> {
        let upload = |name| {
            if prefix::enabled(source) {
                return source.output(row_cells());
            }
            let mut words = source.words::<4>(name, row_cells())?;
            if let Some(layout) = layout {
                layout.seed(&mut words);
            }
            source.upload(&words, 0)
        };
        Ok(Self {
            diagonal: upload("D")?,
            reference: upload("aref")?,
            friction: upload("frictionloss")?,
            kind: if source.standalone || source.root.join("type.bin").is_file() {
                upload("type")?
            } else {
                0
            },
        })
    }
}

struct Outputs {
    jacobian_velocity: CUdeviceptr,
    position: CUdeviceptr,
    margin: CUdeviceptr,
    velocity: CUdeviceptr,
    status: CUdeviceptr,
}

impl Outputs {
    fn scatter(&self, source: &Source<'_>, libraries: Option<[&Path; 2]>) -> Result<Scatter> {
        let [radix, binned] =
            libraries.ok_or("contact velocity requires the native scatter libraries")?;
        Scatter::prepare(
            source,
            radix,
            binned,
            row_cells() * LANES,
            self.jacobian_velocity,
            row_cells(),
        )
    }

    fn allocate(source: &Source<'_>) -> Result<Self> {
        Ok(Self {
            jacobian_velocity: source.output(row_cells())?,
            position: source.output(row_cells())?,
            margin: source.output(row_cells())?,
            velocity: source.output(row_cells())?,
            status: source.upload(&vec![[0; 4]; world_count()], 0)?,
        })
    }
}

pub(crate) struct Replay<'a> {
    layout: &'a Layout,
    prefix: Option<prefix::Replay<'a>>,
    addresses: allocation::Addresses,
    allocation: Option<allocation::Replay<'a>>,
    clear: Kernel,
    velocity: Kernel,
    parameters: Kernel,
    scatter: Scatter,
    outputs: Outputs,
    jacobian: Option<jacobian::Outputs>,
}

pub(crate) struct Sources {
    pub(crate) frames: Option<ContactFrames>,
    pub(crate) geometry: Option<ContactGeometry>,
}

#[derive(Clone, Copy)]
struct ContactRecords {
    geometry: ContactGeometry,
    material: Material,
}

impl Sources {
    fn records(&self, source: &Source<'_>) -> Result<ContactRecords> {
        let geometry = match self.geometry {
            Some(geometry) => geometry,
            None => ContactGeometry::captured(source, live_jacobian(source))?,
        };
        let material = match geometry.material {
            Some(material) => material,
            None => Material::captured(source)?,
        };
        Ok(ContactRecords { geometry, material })
    }
}

impl<'a> Replay<'a> {
    pub(crate) fn prepare(
        source: &Source<'_>,
        routing: &'a Routing,
        state: &State,
        sparse: &'a SparseBuffers,
        layout: Option<&'a Layout>,
        libraries: Option<[&Path; 2]>,
        sources: Sources,
    ) -> Result<Option<Self>> {
        let Some(layout) = layout else {
            return Ok(None);
        };
        let module = source
            .device
            .load_cubin(&source.root.join("contact_rows.cubin"))?;
        let outputs = Outputs::allocate(source)?;
        let prefix =
            prefix::Replay::prepare(source, routing, state, sparse, sources.frames, &outputs)?;
        let contacts = sources.records(source)?;
        let scatter = outputs.scatter(source, libraries)?;
        let addresses = allocation::Addresses::upload(source, routing, layout)?;
        let allocation = allocation::enabled(source)
            .then(|| {
                let frames = sources
                    .frames
                    .ok_or("contact allocation requires the resident body topology")?;
                allocation::Replay::prepare(
                    source,
                    routing,
                    sparse,
                    frames,
                    addresses,
                    outputs.status,
                    contacts,
                )
            })
            .transpose()?;
        let pose = state
            .pose
            .ok_or("contact velocity requires a resident pose")?;
        let input = jacobian::Inputs {
            sparse,
            addresses: addresses.rows,
            speed: pose.velocity,
            status: outputs.status,
            records: scatter.descriptor(),
            contacts,
        };
        let (velocity, jacobian) = if live_jacobian(source) {
            let frames = sources
                .frames
                .ok_or("live contact Jacobian requires resident motion axes")?;
            let kernel = jacobian::bind(source, &input, frames)?;
            (
                kernel,
                source.reference(|| jacobian::Outputs::new(sparse, routing, layout))?,
            )
        } else {
            (input.velocity(source, module)?, None)
        };
        let clear = Kernel::linear(
            source,
            module,
            "SonicClearContactVelocity",
            ROWS as u32,
            BLOCK,
            vec![
                Arg::Address(addresses.slots),
                Arg::Address(outputs.jacobian_velocity),
                Arg::Unsigned(worlds()),
            ],
            &[],
        )?;
        let mut row_parameters = row_arguments(
            source,
            routing,
            sparse,
            addresses.slots,
            &state.rows,
            &outputs,
            contacts,
        )?;
        let stride =
            Ownership::Contact.live_width(source, module, CONTACT_ROWS, BLOCK, layout.stride, 0)?;
        row_parameters.extend([Arg::Unsigned(stride), Arg::Unsigned(worlds())]);
        let parameters = Kernel::linear(
            source,
            module,
            CONTACT_ROWS,
            stride,
            BLOCK,
            row_parameters,
            &[],
        )?;
        Ok(Some(Self {
            layout,
            prefix,
            addresses,
            allocation,
            clear,
            velocity,
            parameters,
            scatter,
            outputs,
            jacobian,
        }))
    }

    pub(crate) fn reset(&self) -> [CudaGraphStage<'static>; 2] {
        self.scatter.reset_stages()
    }

    pub(crate) fn clear_addresses(&self) -> [CudaGraphStage<'static>; 2] {
        [
            (self.addresses.slots, row_cells()),
            (self.addresses.rows, row_cells() * COMPONENTS),
        ]
        .map(|(destination, cells)| CudaGraphStage::Fill {
            destination,
            byte: 0xff,
            bytes: cells * 4,
            predecessors: &[],
        })
    }

    pub(crate) fn status(&self) -> CUdeviceptr {
        self.outputs.status
    }

    pub(crate) fn prefix(&self) -> Vec<CudaGraphStage<'_>> {
        self.prefix
            .as_ref()
            .map_or_else(Vec::new, prefix::Replay::stages)
    }

    pub(crate) fn allocation(&self) -> Vec<CudaGraphStage<'_>> {
        self.allocation
            .as_ref()
            .map_or_else(Vec::new, allocation::Replay::stages)
    }

    pub(crate) fn produce(&self) -> [CudaGraphStage<'_>; 2] {
        [self.clear.stage(), self.velocity.stage()]
    }

    pub(crate) fn publish(&self, source: &Source<'_>, stream: CUstream) -> Result<()> {
        self.scatter.enqueue(source.device, stream)
    }

    pub(crate) fn update(&self) -> [CudaGraphStage<'_>; 1] {
        [self.parameters.stage()]
    }

    pub(crate) fn compare(&self, source: &Source<'_>, rows: &Parameters) -> Result<usize> {
        let prefix_values = self
            .prefix
            .as_ref()
            .map(|prefix| prefix.compare(source, self.layout))
            .transpose()?
            .unwrap_or(0);
        let allocation_values = self
            .allocation
            .as_ref()
            .map(|allocation| allocation.compare(source, self.layout))
            .transpose()?
            .unwrap_or(0);
        let jacobian_values = self
            .jacobian
            .as_ref()
            .map(|outputs| outputs.compare(source))
            .transpose()?
            .unwrap_or(0);
        let mut status = vec![0; 4 * world_count()];
        source
            .device
            .copy_bytes_d2h(&mut status, self.outputs.status)?;
        if status.iter().any(|&byte| byte != 0) {
            return Err("generated rigid contact row reported a failure".into());
        }
        let records = self.scatter.record_count(source.device)?;
        if records != self.layout.records {
            return Err(format!(
                "expected {} contact velocity contributions, got {records}",
                self.layout.records
            )
            .into());
        }
        println!(
            "Contact velocity scatter emitted {records} records and sorted {} slots",
            row_cells() * LANES
        );
        compare_cells(
            source,
            "contact_row_Jqvel",
            self.outputs.jacobian_velocity,
            ROWS,
            |world, row| self.layout.active(world * ROWS + row),
        )?;
        for (name, address) in [
            ("contact_row_pos", self.outputs.position),
            ("contact_row_margin", self.outputs.margin),
            ("contact_row_vel", self.outputs.velocity),
        ] {
            compare_cells(source, name, address, ROWS, |world, row| {
                self.prefix.as_ref().map_or_else(
                    || self.layout.active(world * ROWS + row),
                    |prefix| row < prefix.routing.rows(world),
                )
            })?;
        }
        for (name, address) in [
            ("type", rows.kind),
            ("D", rows.diagonal),
            ("aref", rows.reference),
            ("frictionloss", rows.friction),
        ] {
            compare(source, name, address, ROWS, |world| {
                self.prefix
                    .as_ref()
                    .map_or(ROWS, |prefix| prefix.routing.rows(world))
            })?;
        }
        let active = (0..row_cells())
            .filter(|&index| self.layout.active(index))
            .count();
        println!(
            "Contact rows to Newton: {} bitwise values across {active} rigid contact rows",
            8 * active
        );
        Ok(8 * active + jacobian_values + allocation_values + prefix_values)
    }
}

fn row_arguments(
    source: &Source<'_>,
    routing: &Routing,
    sparse: &SparseBuffers,
    slots: CUdeviceptr,
    rows: &Parameters,
    outputs: &Outputs,
    contacts: ContactRecords,
) -> Result<Vec<Arg>> {
    use Arg::Address;
    let field = |name, cells| source.field::<4>(name, cells);
    let material = contacts.material;
    Ok(vec![
        field("euler_timestep", 1)?,
        field("contact_ratio", 1)?,
        field("contact_body_weight", 2 * BODIES)?,
        field("contact_geom_body", GEOMS)?,
        Arg::Boolean(source.words::<1>("contact_reference_safe", 1)?[0] == [1]),
        Address(routing.counts.equalities),
        Address(routing.counts.frictions),
        Address(routing.counts.limits),
        Address(sparse.active_word),
        Address(slots),
        Address(outputs.jacobian_velocity),
        Address(contacts.geometry.distance),
        Address(material.dimension),
        Address(material.margin),
        Address(material.geom),
        Address(material.friction),
        Address(material.solref),
        Address(material.solimp),
        Address(rows.kind),
        Address(outputs.position),
        Address(outputs.margin),
        Address(rows.diagonal),
        Address(outputs.velocity),
        Address(rows.reference),
        Address(rows.friction),
        Address(outputs.status),
    ])
}
