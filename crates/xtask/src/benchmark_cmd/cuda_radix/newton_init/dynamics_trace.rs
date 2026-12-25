// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{DOFS, Format, Result, SAMPLES, ZipArchive, fs, write_field};
use std::path::Path;

const BODIES: usize = 47;
const JOINTS: usize = 44;

pub(super) fn stage(
    zip: &mut ZipArchive<fs::File>,
    target: &Path,
    build: &Path,
    snapshots: bool,
) -> Result<()> {
    use Format::{F32, I32};
    for (name, format, shape) in [
        ("qpos0", F32, &[68][..]),
        ("body_parentid", I32, &[BODIES]),
        ("body_jntnum", I32, &[BODIES]),
        ("body_jntadr", I32, &[BODIES]),
        ("body_rootid", I32, &[BODIES]),
        ("body_mass", F32, &[BODIES]),
        ("body_subtreemass", F32, &[BODIES]),
        ("body_subtreenum", I32, &[BODIES]),
        ("body_pos", F32, &[BODIES, 3]),
        ("body_quat", F32, &[BODIES, 4]),
        ("body_ipos", F32, &[BODIES, 3]),
        ("body_iquat", F32, &[BODIES, 4]),
        ("body_inertia", F32, &[BODIES, 3]),
        ("jnt_bodyid", I32, &[JOINTS]),
        ("jnt_pos", F32, &[JOINTS, 3]),
        ("jnt_axis", F32, &[JOINTS, 3]),
        ("body_branches", I32, &[84]),
        ("body_branch_start", I32, &[12]),
        ("dof_bodyid", I32, &[DOFS]),
        ("dof_parentid", I32, &[DOFS]),
        ("dof_armature", F32, &[DOFS]),
        ("M_rownnz", I32, &[DOFS]),
        ("M_rowadr", I32, &[DOFS]),
        ("body_dofadr", I32, &[BODIES]),
        ("body_dofnum", I32, &[BODIES]),
        ("body_gravcomp", F32, &[BODIES]),
        ("body_isdofancestor", I32, &[BODIES, 64]),
        ("gravity", F32, &[3]),
    ] {
        write_field(zip, target, name, format, shape)?;
    }
    if snapshots {
        for (name, width) in [
            ("xpos", BODIES * 3),
            ("xquat", BODIES * 4),
            ("xanchor", JOINTS * 3),
            ("xaxis", JOINTS * 3),
            ("xipos", BODIES * 3),
            ("xiquat", BODIES * 4),
            ("subtree_com", BODIES * 3),
            ("cinert", BODIES * 10),
            ("cdof", DOFS * 6),
            ("crb", BODIES * 10),
            ("cvel", BODIES * 6),
            ("cdof_dot", DOFS * 6),
            ("cacc", BODIES * 6),
            ("cfrc_int", BODIES * 6),
            ("qfrc_spring", DOFS),
            ("qfrc_damper", DOFS),
        ] {
            write_field(zip, target, name, F32, &[SAMPLES, width])?;
        }
    }
    for module in ["kinematics", "inertial", "center", "mass", "body"] {
        let name = format!("{module}.cubin");
        fs::copy(build.join(&name), target.join(name))?;
    }
    Ok(())
}
