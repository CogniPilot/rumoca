// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{GEOMETRIES, PAIRS, capsule_inputs, contact_capacity, convex, floor_plane};
use crate::{
    Arg, BLOCK, CUdeviceptr, CudaGraphStage, ROWS, Result, Source, compare_cells,
    iteration::Kernel, resident::Buffers, row_cells, world_count, worlds,
};
use std::collections::BTreeSet;

const SAMPLE_WIDTH: usize = 17;

fn pair_cells() -> usize {
    world_count() * GEOMETRIES
}

#[derive(Clone, Copy)]
pub(crate) struct Material {
    pub(crate) geom: CUdeviceptr,
    pub(crate) dimension: CUdeviceptr,
    pub(crate) flags: CUdeviceptr,
    pub(crate) margin: CUdeviceptr,
    pub(crate) friction: CUdeviceptr,
    pub(crate) solref: CUdeviceptr,
    pub(crate) solimp: CUdeviceptr,
    endpoint: CUdeviceptr,
}

impl Material {
    fn load(mut field: impl FnMut(&str, usize) -> Result<CUdeviceptr>) -> Result<Self> {
        Ok(Self {
            geom: field("contact_geom", 2)?,
            dimension: field("contact_dim", 1)?,
            flags: field("contact_type", 1)?,
            margin: field("contact_includemargin", 1)?,
            friction: field("contact_friction", 5)?,
            solref: field("contact_solref", 2)?,
            solimp: field("contact_solimp", 5)?,
            endpoint: field("contact_geomcollisionid", 1)?,
        })
    }

    pub(crate) fn captured(source: &Source<'_>) -> Result<Self> {
        Self::load(|name, width| {
            if matches!(name, "contact_type" | "contact_geomcollisionid")
                && !source.root.join(format!("{name}.bin")).is_file()
            {
                return Ok(0);
            }
            source.upload(&source.words::<4>(name, row_cells() * width)?, 0)
        })
    }

    fn output(source: &Source<'_>) -> Result<Self> {
        Self::load(|_, width| source.output(row_cells() * width))
    }

    pub(super) fn compare(&self, source: &Source<'_>, counts: &[i32]) -> Result<usize> {
        let mut words = 0;
        for (name, pointer, width) in [
            ("contact_geom", self.geom, 2),
            ("contact_geomcollisionid", self.endpoint, 1),
            ("contact_type", self.flags, 1),
            ("contact_dim", self.dimension, 1),
            ("contact_includemargin", self.margin, 1),
            ("contact_friction", self.friction, 5),
            ("contact_solref", self.solref, 2),
            ("contact_solimp", self.solimp, 5),
        ] {
            words += compare_cells(source, name, pointer, ROWS * width, |world, cell| {
                cell / width < counts[world] as usize
            })?;
        }
        Ok(words)
    }
}

pub(super) struct Scratch {
    floor: u32,
    pub(super) masks: CUdeviceptr,
    mask_words: usize,
    samples: CUdeviceptr,
    pub(super) material: Material,
}

impl Scratch {
    pub(super) fn prepare(source: &Source<'_>, buffers: &mut Buffers) -> Result<Option<Self>> {
        if !source.root.join("geom_priority.bin").is_file() {
            return Ok(None);
        }
        let kinds = source.words::<4>("geom_type", GEOMETRIES)?;
        let floor = floor_plane(&kinds)?;
        let pairs = source.words::<4>("nxn_geom_pair_filtered", PAIRS * 2)?;
        let convex_enabled = source.root.join("convex_gjk.cubin").is_file();
        let mut capsules = BTreeSet::new();
        let mut convex_pairs = BTreeSet::new();
        for pair in pairs.as_chunks::<2>().0 {
            let mut indices = [pair[0], pair[1]].map(|id| u32::from_le_bytes(id) as usize);
            // Broadphase orders each pair by type before dispatching it.
            indices.sort_by_key(|&id| i32::from_le_bytes(kinds[id]));
            let [first, second] = indices;
            let [left, right] = indices.map(|id| i32::from_le_bytes(kinds[id]));
            if convex_enabled
                && convex::FAMILIES.contains(&(left, right))
                && !convex_pairs.insert(indices)
            {
                return Err("duplicate implicit convex pair in the model".into());
            }
            if first == floor && right == 3 && !capsules.insert(second) {
                return Err("duplicate plane-capsule pair in the model".into());
            }
        }
        crate::resident::load_constants(
            source.device,
            source.root,
            &[
                ("geom_priority", GEOMETRIES),
                ("geom_condim", GEOMETRIES),
                ("geom_friction", GEOMETRIES * 3),
                ("geom_solref", GEOMETRIES * 2),
                ("geom_solimp", GEOMETRIES * 5),
            ],
            buffers,
        )?;
        let mask_words = pair_cells()
            + if convex_enabled {
                convex::active_words()
            } else {
                0
            };
        Ok(Some(Self {
            floor: floor as u32,
            masks: source.output(mask_words)?,
            mask_words,
            samples: source.output(pair_cells() * SAMPLE_WIDTH)?,
            material: Material::output(source)?,
        }))
    }

    pub(super) fn clear(&self) -> CudaGraphStage<'_> {
        CudaGraphStage::Fill {
            destination: self.masks,
            byte: 0,
            bytes: self.mask_words * 4,
            predecessors: &[],
        }
    }

    pub(super) fn bind(
        &self,
        source: &Source<'_>,
        buffers: &Buffers,
        clear: [CUdeviceptr; 3],
        contacts: super::ContactGeometry,
    ) -> Result<Vec<Kernel>> {
        let module = source
            .device
            .load_cubin(&source.root.join("plane_capsule.cubin"))?;
        let evaluate = capsule_inputs(buffers)
            .chain([self.masks, self.samples, clear[2]])
            .map(Arg::Address)
            .chain([
                Arg::Unsigned(contact_capacity() as u32),
                Arg::Unsigned(worlds()),
            ])
            .collect();
        let publish = self.publish_arguments(buffers, clear, contacts);
        let (entry, blocks) = if source.root.join("warp_contact_pack").try_exists()?
            && source
                .device
                .has_function(module, "SonicPublishPlaneCapsuleWarp")?
        {
            ("SonicPublishPlaneCapsuleWarp", worlds())
        } else {
            ("SonicPublishPlaneCapsule", worlds().div_ceil(32))
        };
        let has_convex = self.mask_words > pair_cells();
        let plane = |predecessor| -> Result<[Kernel; 2]> {
            Ok([
                Kernel::bind(
                    source,
                    module,
                    "SonicEvaluatePlaneCapsule",
                    (
                        [(contact_capacity() as u32).div_ceil(BLOCK), 1, 1],
                        [BLOCK, 1, 1],
                        0,
                    ),
                    evaluate,
                    &[2, predecessor],
                )?,
                Kernel::bind(
                    source,
                    module,
                    entry,
                    ([blocks, 1, 1], [32, 1, 1], 0),
                    publish,
                    &[1, predecessor + 1],
                )?,
            ])
        };
        if !has_convex {
            return Ok(plane(convex::BROADPHASE)?.into());
        }
        let active = self.masks + (pair_cells() * 4) as CUdeviceptr;
        let output = self.material_arguments(buffers, clear, contacts);
        convex::bind(source, buffers, active, clear[2], output, plane)
    }

    fn publish_arguments(
        &self,
        buffers: &Buffers,
        clear: [CUdeviceptr; 3],
        contacts: super::ContactGeometry,
    ) -> Vec<Arg> {
        [self.masks, self.samples]
            .into_iter()
            .map(Arg::Address)
            .chain(self.material_arguments(buffers, clear, contacts))
            .chain([Arg::Unsigned(self.floor), Arg::Unsigned(worlds())])
            .collect()
    }

    fn material_arguments(
        &self,
        buffers: &Buffers,
        clear: [CUdeviceptr; 3],
        contacts: super::ContactGeometry,
    ) -> Vec<Arg> {
        [
            buffers["geom_priority"],
            buffers["geom_condim"],
            buffers["geom_margin"],
            buffers["geom_friction"],
            buffers["geom_solref"],
            buffers["geom_solimp"],
            contacts.distance,
            contacts.position,
            contacts.frame,
            self.material.geom,
            self.material.endpoint,
            self.material.flags,
            self.material.dimension,
            self.material.margin,
            self.material.friction,
            self.material.solref,
            self.material.solimp,
            clear[1],
            clear[2],
        ]
        .into_iter()
        .map(Arg::Address)
        .collect()
    }
}
