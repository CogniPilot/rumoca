// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Feed resident poses and the published broadphase queue into the same
//! checked narrowphase kernels used by the independent stage verifier.

use super::{
    Arg, Buffers, CUdeviceptr, Kernel, ROWS, Result, Source, capsule_inputs, contact_capacity,
};
use crate::{
    WarpRelease,
    sonic_convex_gjk::{geometry, launch},
    world_count, worlds,
};

const LANES: u32 = 64;
pub(super) const BROADPHASE: usize = 3;
pub(super) const FAMILIES: &[(i32, i32)] = &geometry::FAMILIES;

pub(super) fn active_words() -> usize {
    world_count() * (1 + ROWS)
}

pub(super) fn bind(
    source: &Source<'_>,
    buffers: &Buffers,
    active: CUdeviceptr,
    status: CUdeviceptr,
    material: Vec<Arg>,
    plane: impl FnOnce(usize) -> Result<[Kernel; 2]>,
) -> Result<Vec<Kernel>> {
    let narrowphase = source
        .device
        .load_cubin_or_baseline(&source.root.join("convex_gjk.cubin"), launch::LEGACY)?;
    if !crate::resident_limits::config().mjlab_update.is_empty() {
        // Require the selectable cubin so that an archive cannot silently
        // use the wrong polygon rule after the first mesh contact.
        let (flag, bytes) = source
            .device
            .module_global(narrowphase, "SonicConvexWarp42")
            .map_err(|e| format!("rebuild --convex-cubin with selectable Warp clipping: {e}"))?;
        if bytes != size_of::<u32>() {
            return Err("invalid convex clipping selector".into());
        }
        let warp42 = u32::from(source.warp_release == WarpRelease::Warp42);
        source.device.copy_bytes_h2d(flag, &warp42.to_le_bytes())?;
    }
    let publication = source
        .device
        .load_cubin(&source.root.join("convex_publication.cubin"))?;
    let records = source.output(contact_capacity() * 26)?;
    let outcome = source.output(contact_capacity())?;
    let mut input = capsule_inputs(buffers)
        .map(Arg::Address)
        .collect::<Vec<_>>();
    let plan = launch::Launch::bind(source.device, narrowphase, contact_capacity() as u32)?;
    input.extend(geometry::mesh_inputs(
        source.device,
        source.root,
        plan.support,
    )?);
    input.extend(
        [
            source.output(contact_capacity() * 65)?,
            source.output(contact_capacity() * 33)?,
            records,
            outcome,
        ]
        .map(Arg::Address),
    );
    let limits = [
        Arg::Unsigned(contact_capacity() as u32),
        Arg::Unsigned(worlds()),
    ];
    input.extend(limits.clone());
    let launch = (
        [(contact_capacity() as u32).div_ceil(LANES), 1, 1],
        [LANES, 1, 1],
        0,
    );
    let mut kernels = Vec::new();
    for submission in plan.submissions(&input)? {
        kernels.push(Kernel::bind(
            source,
            narrowphase,
            plan.entry(),
            submission.dimensions(),
            submission.arguments,
            &[BROADPHASE + kernels.len()],
        )?);
    }
    // Evaluate convex families first, but append their contacts after the floor.
    kernels.extend(plane(BROADPHASE + kernels.len())?);
    let collect = [
        buffers["ncollision"],
        buffers["collision_pair"],
        buffers["collision_worldid"],
        buffers["geom_type"],
        records,
        outcome,
        active,
        status,
    ]
    .into_iter()
    .map(Arg::Address)
    .chain(limits)
    .collect();
    kernels.push(Kernel::bind(
        source,
        publication,
        "SonicCollectConvex",
        launch,
        collect,
        &[BROADPHASE + kernels.len()],
    )?);
    let publish = [active, records, buffers["collision_pair"]]
        .into_iter()
        .map(Arg::Address)
        .chain(material)
        .chain([Arg::Unsigned(worlds())])
        .collect();
    kernels.push(Kernel::linear(
        source,
        publication,
        "SonicPublishConvex",
        1,
        32,
        publish,
        &[BROADPHASE + kernels.len()],
    )?);
    Ok(kernels)
}
