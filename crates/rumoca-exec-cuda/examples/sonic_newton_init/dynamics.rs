// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind resident kinematics, inertia, and force stages to the Newton state.

use crate::{
    CUdeviceptr, CUmodule, Result, Source, State, WarpRelease, collision, iteration::Kernel,
    resident, resident_limits::config, world_count, worlds,
};
use std::collections::BTreeMap;

pub(crate) fn enabled(source: &Source<'_>) -> bool {
    source.root.join("body.cubin").is_file()
}

pub(crate) type Output = (&'static str, CUdeviceptr, usize);

#[derive(Clone, Copy)]
pub(crate) struct ContactFrames {
    pub(crate) lanes: Option<CUmodule>,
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
    let mut schedule = resident::prepare_kernels(&buffers, true);
    // The optional module also selects the matching position integrator.
    if source.warp_release == WarpRelease::Warp42 && !config().mjlab_recorded_physics {
        use_kinematics_lanes(source, &mut schedule[0][0])?;
    }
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
            if let Some(rows) = kernel.independent_rows {
                let parents = phase.len().checked_sub(1);
                phase.push(Kernel::independent(
                    source,
                    modules[kernel.module],
                    kernel.symbol,
                    rows.try_into()?,
                    kernel.block,
                    kernel.arguments,
                    parents.as_slice(),
                )?);
                continue;
            }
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
        lanes: modules.get("kinematics_lanes").copied(),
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

fn use_kinematics_lanes(source: &Source<'_>, kernel: &mut resident::Kernel) -> Result<()> {
    let read = |name| -> Result<Vec<i32>> {
        Ok(source
            .words(name, resident::BODIES)?
            .into_iter()
            .map(i32::from_le_bytes)
            .collect())
    };
    validate_lanes(
        &read("body_parentid")?,
        &read("body_jntnum")?,
        &read("body_jntadr")?,
    )?;
    kernel.module = "kinematics_lanes";
    kernel.symbol = "Agibot089KinematicsLanes";
    kernel.block = (resident::BODIES - 1).try_into()?;
    kernel.grid = worlds();
    Ok(())
}

/// Each non-world body owns one lane and up to one joint. Four doubling
/// rounds can compose paths of up to sixteen poses including the root.
fn validate_lanes(parent: &[i32], count: &[i32], start: &[i32]) -> Result<()> {
    if [parent.len(), count.len(), start.len()] != [resident::BODIES; 3]
        || parent[0] != 0
        || count[0] != 0
    {
        return Err("unexpected kinematics body layout".into());
    }
    let mut depths = [0; resident::BODIES];
    let mut joints = 0;
    for body in 1..resident::BODIES {
        let previous = usize::try_from(parent[body])?;
        if previous >= body || (previous == 0) != (body == 1) {
            return Err("expected one parent-first kinematics tree".into());
        }
        depths[body] = depths[previous] + 1;
        if depths[body] > 16 {
            return Err("kinematics tree exceeds four pointer jumps".into());
        }
        match count[body] {
            0 if start[body] == -1 => (),
            1 if start[body] == joints => joints += 1,
            _ => return Err("expected at most one ordered joint per body".into()),
        }
    }
    if joints as usize != resident::JOINTS {
        return Err("unexpected kinematics joint count".into());
    }
    Ok(())
}

fn bind_buffers(source: &Source<'_>, state: &State) -> Result<resident::Buffers> {
    let worlds = world_count();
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
    buffers.bind("ctrl", source.input("ctrl", resident::MOTORS)?)?;
    buffers.bind(
        "qfrc_applied",
        source.fixed_input("qfrc_applied", resident::DOFS)?,
    )?;
    let output = resident::STATE[1..]
        .iter()
        .chain(resident::FORCE_OUTPUTS)
        .chain(resident::FORCE_SCRATCH)
        .filter(|&&(name, _)| !matches!(name, "M" | "qfrc_smooth"));
    resident::init_state(source.device, output, &mut buffers)?;
    Ok(buffers)
}

#[test]
fn lanes_require_one_parent_first_tree_and_a_bounded_path() {
    let mut parent = [1; resident::BODIES];
    parent[..2].fill(0);
    let mut count = [0; resident::BODIES];
    count[1..=resident::JOINTS].fill(1);
    let mut start = [-1; resident::BODIES];
    for (index, joint) in start[1..=resident::JOINTS].iter_mut().enumerate() {
        *joint = index as i32;
    }
    assert!(validate_lanes(&parent, &count, &start).is_ok());
    count[1] = 2;
    assert!(validate_lanes(&parent, &count, &start).is_err());
    count[1] = 1;
    for invalid in [-1, 0, 2] {
        parent[2] = invalid;
        assert!(validate_lanes(&parent, &count, &start).is_err());
    }
    for (index, p) in parent[2..=16].iter_mut().enumerate() {
        *p = (index + 1) as i32;
    }
    assert!(validate_lanes(&parent, &count, &start).is_ok());
    parent[17] = 16;
    assert!(validate_lanes(&parent, &count, &start).is_err());
}
