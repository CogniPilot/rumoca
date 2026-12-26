// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{
    Args, Builds, Format, NewtonInitArgs, PRECISE_CUDA, ROWS, SAMPLES, ZipArchive, build_resident,
    builds::Job, fs, write_field,
};
use anyhow::Result;
use std::path::{Path, PathBuf};

pub(super) struct Artifacts {
    rows: PathBuf,
    jacobian: Option<PathBuf>,
    allocation: Option<PathBuf>,
    prefix: Option<[PathBuf; 2]>,
}

pub(super) fn schedule<'a>(
    builds: &mut Builds<'a>,
    root: &'a Path,
    args: &'a NewtonInitArgs,
    output: &'a Path,
) -> Option<impl FnOnce() -> Result<Artifacts> + use<>> {
    if !args.live.live_contact_rows {
        return None;
    }
    let mut submit = |stage: &'static str,
                      model: &'static str,
                      owners: &'static str,
                      sources: &'static [&'static str],
                      artifact: &'static str,
                      allow_replay: bool| {
        builds.submit(move || {
            let device = Args {
                output: output.join(stage),
                ..args.device.clone()
            };
            let replay = args.replay_stages.as_deref().filter(|_| allow_replay);
            build_resident(
                root,
                (&device, replay),
                model,
                owners,
                sources,
                artifact,
                PRECISE_CUDA,
            )
        })
    };
    let rows = submit(
        "contact-rows",
        "Agibot089ContactRows",
        "contact_row_owners.cuh",
        &["contact_row_resident.cu", "warp_launch_abi.cuh"],
        "contact_rows.cubin",
        true,
    );
    // Archived kernels assume a physical lane for each resident slot.
    let jacobian = args.live.live_contact_jacobian.then(|| {
        submit(
            "contact-jacobian",
            "Agibot089ContactJacobian",
            "contact_jacobian_owners.cuh",
            &["contact_jacobian_resident.cu", "warp_launch_abi.cuh"],
            "contact_jacobian.cubin",
            args.mjlab.mjlab_live_worlds.is_none(),
        )
    });
    // The warp entry has a different grid contract from a replayed scalar stage.
    let allocation = args.live.live_contact_allocation.then(|| {
        submit(
            "contact-allocation",
            "Agibot089ContactLayout",
            "contact_allocation_owners.cuh",
            &["contact_allocation_resident.cu"],
            "contact_allocation.cubin",
            !args.warp_contact_pack && args.mjlab.mjlab_live_worlds.is_none(),
        )
    });
    let prefix = args.live.live_constraint_prefix.then(|| {
        let joints = submit(
            "joint-rows",
            "Agibot089JointRows",
            "joint_row_owners.cuh",
            &["joint_row_resident.cu"],
            "joint_rows.cubin",
            true,
        );
        let connect = submit(
            "connect-rows",
            "Agibot089ConnectRows",
            "connect_row_owners.cuh",
            &["connect_row_resident.cu"],
            "connect_rows.cubin",
            !args.warp_contact_pack,
        );
        (joints, connect)
    });
    Some(move || {
        Ok(Artifacts {
            rows: rows.finish()?,
            jacobian: jacobian.map(Job::finish).transpose()?,
            allocation: allocation.map(Job::finish).transpose()?,
            prefix: match prefix {
                Some((joints, connect)) => Some([joints.finish()?, connect.finish()?]),
                None => None,
            },
        })
    })
}

pub(super) fn stage(
    source: &Path,
    target: &Path,
    artifacts: &Artifacts,
    snapshots: bool,
) -> Result<()> {
    use Format::{Bool, F32, I32};
    let mut zip = ZipArchive::new(fs::File::open(source)?)?;
    for (name, format, shape) in [
        ("contact_stride", I32, &[][..]),
        ("contact_reference_safe", Bool, &[]),
        ("contact_ratio", F32, &[1]),
        ("contact_body_weight", F32, &[47, 2]),
        ("contact_geom_body", I32, &[66]),
        ("nl", I32, &[SAMPLES]),
    ] {
        write_field(&mut zip, target, name, format, shape)?;
    }
    if snapshots {
        for (name, format, shape) in [
            ("type", I32, &[SAMPLES, ROWS][..]),
            ("contact_slots", I32, &[SAMPLES, ROWS]),
            ("contact_row_Jqvel", F32, &[SAMPLES, ROWS]),
            ("contact_row_pos", F32, &[SAMPLES, ROWS]),
            ("contact_row_margin", F32, &[SAMPLES, ROWS]),
            ("contact_row_vel", F32, &[SAMPLES, ROWS]),
            ("contact_dist", F32, &[SAMPLES, ROWS]),
            ("contact_includemargin", F32, &[SAMPLES, ROWS]),
            ("contact_dim", I32, &[SAMPLES, ROWS]),
            ("contact_geom", I32, &[SAMPLES, ROWS * 2]),
            ("contact_friction", F32, &[SAMPLES, ROWS * 5]),
            ("contact_solref", F32, &[SAMPLES, ROWS * 2]),
            ("contact_solimp", F32, &[SAMPLES, ROWS * 5]),
        ] {
            write_field(&mut zip, target, name, format, shape)?;
        }
    }
    fs::copy(&artifacts.rows, target.join("contact_rows.cubin"))?;
    if let Some(jacobian) = &artifacts.jacobian {
        write_field(&mut zip, target, "contact_body_weld", I32, &[47])?;
        if snapshots {
            write_field(&mut zip, target, "contact_pos", F32, &[SAMPLES, ROWS * 3])?;
            write_field(&mut zip, target, "contact_frame", F32, &[SAMPLES, ROWS * 9])?;
        }
        fs::copy(jacobian, target.join("contact_jacobian.cubin"))?;
    }
    if let Some(allocation) = &artifacts.allocation {
        if snapshots {
            write_field(&mut zip, target, "contact_type", I32, &[SAMPLES, ROWS])?;
        }
        write_field(&mut zip, target, "contact_count", I32, &[SAMPLES])?;
        fs::copy(allocation, target.join("contact_allocation.cubin"))?;
    }
    if let Some([joints, connect]) = &artifacts.prefix {
        stage_prefix(&mut zip, target)?;
        if snapshots {
            write_field(&mut zip, target, "id", I32, &[SAMPLES, ROWS])?;
        }
        fs::copy(joints, target.join("joint_rows.cubin"))?;
        fs::copy(connect, target.join("connect_rows.cubin"))?;
    }
    Ok(())
}

fn stage_prefix(zip: &mut ZipArchive<fs::File>, target: &Path) -> Result<()> {
    use super::DOFS;
    use Format::{F32, I32};
    for (name, format, shape) in [
        ("eq_obj1id", I32, &[6][..]),
        ("eq_obj2id", I32, &[6]),
        ("eq_solref", F32, &[6, 2]),
        ("eq_solimp", F32, &[6, 5]),
        ("eq_data", F32, &[6, 12]),
        ("eq_connect_adr", I32, &[6]),
        ("eq_active", I32, &[SAMPLES, 6]),
        ("dof_solref", F32, &[DOFS, 2]),
        ("dof_solimp", F32, &[DOFS, 5]),
        ("dof_invweight0", F32, &[DOFS]),
        ("dof_frictionloss", F32, &[DOFS]),
        ("jnt_solref", F32, &[44, 2]),
        ("jnt_solimp", F32, &[44, 5]),
        ("jnt_range", F32, &[44, 2]),
        ("jnt_margin", F32, &[44]),
        ("jnt_limited_slide_hinge_adr", I32, &[35]),
    ] {
        write_field(zip, target, name, format, shape)?;
    }
    Ok(())
}
