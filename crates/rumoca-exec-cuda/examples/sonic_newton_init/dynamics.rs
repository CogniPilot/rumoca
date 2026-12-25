// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind resident kinematics, inertia, and force stages to the Newton state.

use crate::{CUdeviceptr, Result, Source, State, WORLDS, collision, iteration::Kernel, resident};
use std::collections::BTreeMap;

pub(crate) fn enabled(source: &Source<'_>) -> bool {
    source.root.join("body.cubin").is_file()
}

pub(crate) type Output = (&'static str, CUdeviceptr, usize);

#[derive(Clone, Copy)]
pub(crate) struct ContactFrames {
    pub(crate) controls: CUdeviceptr,
    pub(crate) roots: CUdeviceptr,
    pub(crate) dof_count: CUdeviceptr,
    pub(crate) dof_start: CUdeviceptr,
    pub(crate) dof_parent: CUdeviceptr,
    pub(crate) centers: CUdeviceptr,
    pub(crate) axes: CUdeviceptr,
    pub(crate) positions: CUdeviceptr,
    pub(crate) orientations: CUdeviceptr,
    pub(crate) velocities: CUdeviceptr,
    pub(crate) derivatives: CUdeviceptr,
}

pub(crate) struct Prepared {
    pub(crate) kernels: [Vec<Kernel>; 4],
    pub(crate) outputs: Vec<Output>,
    pub(crate) frames: ContactFrames,
    pub(crate) collision: Option<collision::Replay>,
}

pub(crate) fn prepare(source: &Source<'_>, state: &State) -> Result<Prepared> {
    let mut buffers = bind_buffers(source, state)?;
    let collision = collision::Replay::prepare(source, &mut buffers)?;
    let schedule = resident::prepare_kernels(&buffers, true);
    let mut modules = BTreeMap::new();
    for kernel in schedule.iter().flatten() {
        if let std::collections::btree_map::Entry::Vacant(entry) = modules.entry(kernel.module) {
            let path = source.root.join(format!("{}.cubin", kernel.module));
            entry.insert(source.device.load_cubin(&path)?);
        }
    }
    let mut kernels = std::array::from_fn(|_| Vec::new());
    for (phase, launches) in kernels.iter_mut().zip(schedule) {
        for kernel in launches {
            phase.push(Kernel::bind(
                source,
                modules[kernel.module],
                kernel.symbol,
                (
                    [kernel.grid, 1, 1],
                    [kernel.block, 1, 1],
                    kernel.shared_bytes,
                ),
                kernel.arguments,
                phase.len().checked_sub(1).as_slice(),
            )?);
        }
    }
    let outputs = resident::STATE[1..]
        .iter()
        .chain(resident::FORCE_OUTPUTS)
        .map(|&(name, width)| (name, buffers[name], width))
        .collect();
    let frames = ContactFrames {
        controls: buffers["ctrl"],
        roots: buffers["body_rootid"],
        dof_count: buffers["body_dofnum"],
        dof_start: buffers["body_dofadr"],
        dof_parent: buffers["dof_parentid"],
        centers: buffers["subtree_com"],
        axes: buffers["cdof"],
        positions: buffers["xpos"],
        orientations: buffers["xquat"],
        velocities: buffers["cvel"],
        derivatives: buffers["cdof_dot"],
    };
    Ok(Prepared {
        kernels,
        outputs,
        frames,
        collision,
    })
}

fn bind_buffers(source: &Source<'_>, state: &State) -> Result<resident::Buffers> {
    let worlds = WORLDS as usize;
    let pose = state
        .pose
        .ok_or("resident dynamics requires an Euler pose")?;
    let mut buffers = resident::Buffers::new(worlds);
    for layout in [resident::CONSTANTS, resident::FORCE_CONSTANTS] {
        resident::load_constants(source.device, source.root, layout, &mut buffers)?;
    }
    for (name, address) in [
        ("qpos", pose.position),
        ("qvel", pose.velocity),
        ("M", state.mass_matrix),
        ("qfrc_smooth", state.smooth_force),
    ] {
        buffers.bind(name, address)?;
    }
    resident::load_constants(
        source.device,
        source.root,
        &[
            ("ctrl", worlds * resident::MOTORS),
            ("qfrc_applied", worlds * resident::DOFS),
        ],
        &mut buffers,
    )?;
    let output = resident::STATE[1..]
        .iter()
        .chain(resident::FORCE_OUTPUTS)
        .chain(resident::FORCE_SCRATCH)
        .filter(|&&(name, _)| !matches!(name, "M" | "qfrc_smooth"));
    resident::init_state(source.device, output, &mut buffers)?;
    Ok(buffers)
}
