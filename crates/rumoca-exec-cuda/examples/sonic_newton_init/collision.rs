// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Run resident geometry, broadphase, and primitive and convex narrowphase.

mod attachments;
mod convex;
mod publication;

use crate::{
    Arg, BLOCK, CUdeviceptr, CudaGraphStage, ROWS, Result, Source, compare, compare_cells,
    iteration::Kernel,
    resident::{self, BODIES, Buffers, collision as launch},
    row_cells, world_count,
};

pub(crate) use publication::Material;

const GEOMETRIES: usize = launch::GEOMETRIES;
const PAIRS: usize = launch::PAIRS;

fn contact_capacity() -> usize {
    world_count() * launch::PER_WORLD_CAPACITY
}

#[derive(Clone, Copy)]
pub(crate) struct ContactGeometry {
    pub(crate) distance: CUdeviceptr,
    pub(crate) position: CUdeviceptr,
    pub(crate) frame: CUdeviceptr,
    pub(crate) count: Option<CUdeviceptr>,
    pub(crate) material: Option<Material>,
}

impl ContactGeometry {
    fn output(source: &Source<'_>, count: CUdeviceptr) -> Result<Self> {
        Ok(Self {
            distance: source.output(row_cells())?,
            position: source.output(row_cells() * 3)?,
            frame: source.output(row_cells() * 9)?,
            count: Some(count),
            material: None,
        })
    }

    pub(crate) fn captured(source: &Source<'_>, with_frames: bool) -> Result<Self> {
        let upload = |name, width| source.upload(&source.words::<4>(name, row_cells() * width)?, 0);
        Ok(Self {
            distance: upload("contact_dist", 1)?,
            position: if with_frames {
                upload("contact_pos", 3)?
            } else {
                0
            },
            frame: if with_frames {
                upload("contact_frame", 9)?
            } else {
                0
            },
            count: None,
            material: None,
        })
    }
}

pub(crate) struct Replay {
    frame: Kernel,
    attachments: Option<attachments::Attachments>,
    kernels: Vec<Kernel>,
    counts: [CUdeviceptr; 2],
    status: CUdeviceptr,
    queue: [CUdeviceptr; 3],
    geom: [CUdeviceptr; 2],
    contacts: ContactGeometry,
    publication: Option<publication::Scratch>,
    expected: Vec<i32>,
}

impl Replay {
    pub(crate) fn prepare(source: &Source<'_>, buffers: &mut Buffers) -> Result<Option<Self>> {
        let artifact = source.root.join("plane_capsule.cubin");
        if !artifact.is_file() {
            return Ok(None);
        }
        load_buffers(source, buffers)?;
        let max_blocks = u32::from_le_bytes(source.words("broadphase_max_blocks", 1)?[0]);
        if max_blocks == 0 {
            return Err("invalid pinned broadphase grid cap".into());
        }
        let grid = (crate::worlds() * PAIRS as u32)
            .div_ceil(launch::BLOCK)
            .min(max_blocks);
        let expected = source
            .reference(|| read_counts(source, "contact_count", ROWS))?
            .unwrap_or_default();
        // Only counts reset per tick. Preserve any collision failure until
        // the host checks the completed graph, including unrecorded steps.
        let clear = [
            buffers["ncollision"],
            source.output(world_count())?,
            source.upload(&vec![[0; 4]; world_count()], 0)?,
        ];
        let publication = publication::Scratch::prepare(source, buffers)?;
        if source.standalone && publication.is_none() {
            return Err("standalone collision needs live publication".into());
        }
        let mut contacts = ContactGeometry::output(source, clear[1])?;
        contacts.material = publication.as_ref().map(|publish| publish.material);
        let enabled = source.words::<1>("collision_enabled", 1)?[0] == [1];
        let frame = bind(source, launch::geometry(buffers), &[])?;
        let mut kernels = Vec::new();
        if enabled {
            kernels.push(bind(
                source,
                launch::broadphase(buffers, "SonicResidentBroadphase", grid, contact_capacity()),
                &[0],
            )?);
            if let Some(publish) = &publication {
                kernels.extend(publish.bind(source, buffers, clear, contacts)?);
            } else {
                let primitive = source.device.load_cubin(&artifact)?;
                let slots = upload_slots(source, &expected)?;
                kernels.push(Kernel::bind(
                    source,
                    primitive,
                    "SonicResidentPlaneCapsule",
                    (
                        [(contact_capacity() as u32).div_ceil(BLOCK), 1, 1],
                        [BLOCK, 1, 1],
                        0,
                    ),
                    capsule_arguments(buffers, clear, slots, contacts),
                    &[1, 2],
                )?);
            }
        }
        Ok(Some(Self {
            frame,
            attachments: attachments::prepare(source, buffers)?,
            kernels,
            counts: [clear[0], clear[1]],
            status: clear[2],
            queue: [
                buffers["collision_pair"],
                buffers["collision_pairid"],
                buffers["collision_worldid"],
            ],
            geom: [buffers["geom_xpos"], buffers["geom_xquat"]],
            contacts,
            publication,
            expected,
        }))
    }

    pub(crate) fn frame(&self) -> CudaGraphStage<'_> {
        self.frame.stage()
    }

    pub(crate) fn sites(&self) -> Option<CudaGraphStage<'_>> {
        self.attachments.as_ref().map(|a| a.sites.stage())
    }

    pub(crate) fn lights(&self) -> Option<CudaGraphStage<'_>> {
        self.attachments.as_ref().map(|a| a.lights.stage())
    }

    pub(crate) fn attachment_outputs(
        &self,
    ) -> impl Iterator<Item = (&'static str, CUdeviceptr, usize)> {
        self.attachments.iter().flat_map(|a| a.outputs)
    }

    pub(crate) fn stages(&self) -> Vec<CudaGraphStage<'_>> {
        let clear = self
            .counts
            .into_iter()
            .zip([1, world_count()])
            .map(|(destination, words)| CudaGraphStage::Fill {
                destination,
                byte: 0,
                bytes: words * 4,
                predecessors: &[],
            });
        clear
            .chain(self.publication.iter().map(publication::Scratch::clear))
            .chain(self.kernels.iter().map(Kernel::stage))
            .collect()
    }

    pub(crate) fn contacts(&self) -> ContactGeometry {
        self.contacts
    }

    pub(crate) fn status(&self) -> CUdeviceptr {
        self.status
    }

    pub(crate) fn compare(&self, source: &Source<'_>) -> Result<usize> {
        let mut frames = 0;
        for (name, address, width) in [
            ("geom_xpos", self.geom[0], GEOMETRIES * 3),
            ("geom_xquat", self.geom[1], GEOMETRIES * 4),
        ]
        .into_iter()
        .chain(self.attachment_outputs())
        {
            frames += compare(source, name, address, width, |_| width)?;
        }
        let candidates = self.compare_queue(source)?;
        let generated = read_words(source, self.counts[1], world_count())?;
        let status = read_words(source, self.status, world_count())?;
        if generated != self.expected || status.iter().any(|&value| value != 0) {
            return Err(format!("native collision detection differed: generated {generated:?}, expected {:?}, status {status:?}", self.expected).into());
        }
        let mut compared = 0;
        for (name, address, width) in [
            ("contact_dist", self.contacts.distance, 1),
            ("contact_pos", self.contacts.position, 3),
            ("contact_frame", self.contacts.frame, 9),
        ] {
            compared += compare_cells(source, name, address, width * ROWS, |world, cell| {
                cell / width < self.expected[world] as usize
            })?;
        }
        println!(
            "Collision geometry: {candidates} matching candidates, {} contacts and {compared} bitwise geometry words",
            generated.iter().sum::<i32>()
        );
        if let Some(material) = self.contacts.material {
            let words = material.compare(source, &self.expected)?;
            println!("Contact publication: {words} bitwise ordered topology and material words");
            compared += words;
        }
        Ok(compared + frames)
    }

    fn compare_queue(&self, source: &Source<'_>) -> Result<usize> {
        let count = read_words(source, self.counts[0], 1)?[0] as usize;
        let counts = read_counts(source, "broadphase_count", PAIRS)?;
        let total = counts.iter().map(|&value| value as usize).sum::<usize>();
        if count != total || count > contact_capacity() {
            return Err(
                format!("live candidate queue count {count} differs from pinned {total}").into(),
            );
        }
        let pairs = read_words(source, self.queue[0], count * 2)?;
        let ids = read_words(source, self.queue[1], count * 2)?;
        let worlds = read_words(source, self.queue[2], count)?;
        let mut actual: Vec<_> = (0..count)
            .map(|i| {
                [
                    worlds[i],
                    pairs[2 * i],
                    pairs[2 * i + 1],
                    ids[2 * i],
                    ids[2 * i + 1],
                ]
            })
            .collect();
        let pinned = source.words::<4>("broadphase_pairs", world_count() * PAIRS * 4)?;
        let mut expected = Vec::with_capacity(total);
        for (world, (&count, rows)) in counts
            .iter()
            .zip(pinned.as_chunks::<{ PAIRS * 4 }>().0)
            .enumerate()
        {
            for row in rows[..count as usize * 4].as_chunks::<4>().0 {
                expected.push([
                    world as i32,
                    i32::from_le_bytes(row[0]),
                    i32::from_le_bytes(row[1]),
                    i32::from_le_bytes(row[2]),
                    i32::from_le_bytes(row[3]),
                ]);
            }
        }
        actual.sort_unstable();
        expected.sort_unstable();
        if let Some((index, (got, want))) = actual
            .iter()
            .zip(expected)
            .enumerate()
            .find(|(_, (a, b))| **a != *b)
        {
            return Err(
                format!("live candidate record {index}: expected {want:?}, got {got:?}").into(),
            );
        }
        Ok(count)
    }
}

fn bind(source: &Source<'_>, stage: resident::Kernel, predecessors: &[usize]) -> Result<Kernel> {
    let module = source
        .device
        .load_cubin(&source.root.join(format!("{}.cubin", stage.module)))?;
    Kernel::bind(
        source,
        module,
        stage.symbol,
        ([stage.grid, 1, 1], [stage.block, 1, 1], stage.shared_bytes),
        stage.arguments,
        predecessors,
    )
}

fn load_buffers(source: &Source<'_>, buffers: &mut Buffers) -> Result<()> {
    for (name, size, bound) in [
        ("geom_bodyid", GEOMETRIES, BODIES),
        ("nxn_geom_pair_filtered", 2 * PAIRS, GEOMETRIES),
    ] {
        if source
            .words::<4>(name, size)?
            .iter()
            .any(|&word| u32::from_le_bytes(word) as usize >= bound)
        {
            return Err(format!("invalid pinned collision topology {name}").into());
        }
    }
    if source
        .words::<4>("nxn_pairid_filtered", 2 * PAIRS)?
        .iter()
        .any(|&word| word != (-1_i32).to_le_bytes())
    {
        return Err("resident collision replay requires the implicit unsensored pair table".into());
    }
    resident::load_constants(
        source.device,
        source.root,
        &[
            ("geom_bodyid", GEOMETRIES),
            ("geom_type", GEOMETRIES),
            ("geom_pos", GEOMETRIES * 3),
            ("geom_quat", GEOMETRIES * 4),
            ("geom_aabb", GEOMETRIES * 6),
            ("geom_rbound", GEOMETRIES),
            ("geom_margin", GEOMETRIES),
            ("geom_gap", GEOMETRIES),
            ("geom_size", GEOMETRIES * 3),
            ("nxn_geom_pair_filtered", 2 * PAIRS),
            ("nxn_pairid_filtered", 2 * PAIRS),
        ],
        buffers,
    )?;
    for (name, size) in [
        ("geom_xpos", world_count() * GEOMETRIES * 3),
        ("geom_xquat", world_count() * GEOMETRIES * 4),
        ("collision_pair", 2 * contact_capacity()),
        ("collision_pairid", 2 * contact_capacity()),
        ("collision_worldid", contact_capacity()),
        ("ncollision", 1),
    ] {
        buffers.bind(name, source.output(size)?)?;
    }
    Ok(())
}

fn read_counts(source: &Source<'_>, name: &str, capacity: usize) -> Result<Vec<i32>> {
    let counts: Vec<_> = source
        .words(name, world_count())?
        .into_iter()
        .map(i32::from_le_bytes)
        .collect();
    if counts.iter().any(|&count| count as usize > capacity) {
        return Err(format!("invalid captured {name}").into());
    }
    Ok(counts)
}

fn read_words(source: &Source<'_>, address: CUdeviceptr, size: usize) -> Result<Vec<i32>> {
    let mut bytes = vec![0; size * 4];
    source.device.copy_bytes_d2h(&mut bytes, address)?;
    Ok(bytes
        .as_chunks::<4>()
        .0
        .iter()
        .copied()
        .map(i32::from_le_bytes)
        .collect())
}

fn floor_plane(kind: &[[u8; 4]]) -> Result<usize> {
    let plane = kind
        .iter()
        .position(|&word| i32::from_le_bytes(word) == 0)
        .ok_or("missing floor plane")?;
    if kind
        .iter()
        .filter(|&&word| i32::from_le_bytes(word) == 0)
        .count()
        != 1
    {
        return Err("plane-capsule replay requires a single floor plane".into());
    }
    Ok(plane)
}

fn upload_slots(source: &Source<'_>, counts: &[i32]) -> Result<CUdeviceptr> {
    let geom = source.words::<4>("contact_geom", row_cells() * 2)?;
    let endpoint = source.words::<4>("contact_geomcollisionid", row_cells())?;
    let kind = source.words::<4>("geom_type", GEOMETRIES)?;
    let plane = floor_plane(&kind)?;
    let mut slots = vec![-1_i32; world_count() * GEOMETRIES * 2];
    for (world, &count) in counts.iter().enumerate() {
        for slot in 0..count as usize {
            let i = world * ROWS + slot;
            let first = u32::from_le_bytes(geom[2 * i]) as usize;
            let second = u32::from_le_bytes(geom[2 * i + 1]) as usize;
            let endpoint = u32::from_le_bytes(endpoint[i]) as usize;
            if first != plane
                || second >= GEOMETRIES
                || i32::from_le_bytes(kind[second]) != 3
                || endpoint > 1
            {
                return Err(format!(
                    "unsupported captured contact pair or endpoint in snapshot {world}, slot {slot}"
                )
                .into());
            }
            let target = 2 * (world * GEOMETRIES + second) + endpoint;
            if std::mem::replace(&mut slots[target], slot as i32) != -1 {
                return Err("duplicate plane-capsule endpoint in the reference".into());
            }
        }
    }
    source.upload(
        &slots.into_iter().map(i32::to_le_bytes).collect::<Vec<_>>(),
        0,
    )
}

fn capsule_inputs(buffers: &Buffers) -> impl Iterator<Item = CUdeviceptr> + '_ {
    [
        "ncollision",
        "collision_pair",
        "collision_pairid",
        "collision_worldid",
        "geom_type",
        "geom_size",
        "geom_margin",
        "geom_gap",
        "geom_xpos",
        "geom_xquat",
    ]
    .into_iter()
    .map(|name| buffers[name])
}

fn capsule_arguments(
    buffers: &Buffers,
    clear: [CUdeviceptr; 3],
    slots: CUdeviceptr,
    contacts: ContactGeometry,
) -> Vec<Arg> {
    capsule_inputs(buffers)
        .chain([
            slots,
            contacts.distance,
            contacts.position,
            contacts.frame,
            clear[1],
            clear[2],
        ])
        .map(Arg::Address)
        .chain([
            Arg::Unsigned(contact_capacity() as u32),
            Arg::Unsigned(crate::worlds()),
        ])
        .collect()
}
