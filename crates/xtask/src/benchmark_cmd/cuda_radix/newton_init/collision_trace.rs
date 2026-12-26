// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{
    Args, Builds, Format, NewtonInitArgs, PRECISE_CUDA, ROWS, SAMPLES, ZipArchive, build_resident,
    fs, write_field,
};
use anyhow::{Result, ensure};
use std::collections::BTreeSet;
use std::path::{Path, PathBuf};

const GEOMETRIES: usize = 66;
const PAIRS: usize = 1799;
const ATTACHMENT_INPUTS: [(&str, Format, usize); 8] = [
    ("site_bodyid", Format::I32, 4),
    ("site_pos", Format::F32, 12),
    ("site_quat", Format::F32, 16),
    ("light_bodyid", Format::I32, 2),
    ("light_targetbodyid", Format::I32, 2),
    ("light_mode", Format::I32, 2),
    ("light_pos", Format::F32, 6),
    ("light_dir", Format::F32, 6),
];
pub(super) const ATTACHMENT_OUTPUTS: [(&str, usize); 4] = [
    ("site_xpos", 12),
    ("site_xquat", 16),
    ("light_xpos", 6),
    ("light_xdir", 6),
];

/// Older collision archives omit this entire group. An incomplete group must
/// never silently downgrade the verification to the old set of outputs.
pub(super) fn has_attachments(zip: &ZipArchive<fs::File>) -> Result<bool> {
    let names: BTreeSet<_> = zip.file_names().collect();
    let batched = names.contains("batch_ctrl.npy");
    let mut required: Vec<_> = ATTACHMENT_INPUTS
        .iter()
        .map(|(name, _, _)| format!("{name}.npy"))
        .collect();
    for (name, _) in ATTACHMENT_OUTPUTS {
        required.push(format!("{name}.npy"));
        let batch = format!("batch_{name}.npy");
        if batched {
            required.push(batch);
        } else {
            ensure!(
                !names.contains(batch.as_str()),
                "{batch} requires batch_ctrl.npy"
            );
        }
    }
    if !required.iter().any(|name| names.contains(name.as_str())) {
        return Ok(false);
    }
    for name in required {
        ensure!(
            names.contains(name.as_str()),
            "missing attachment field {name}"
        );
    }
    Ok(true)
}

pub(super) struct Artifacts {
    capsule: PathBuf,
    convex: Option<(PathBuf, PathBuf)>,
}

pub(super) fn schedule<'a>(
    builds: &mut Builds<'a>,
    root: &'a Path,
    args: &'a NewtonInitArgs,
    output: &'a Path,
) -> Option<impl FnOnce() -> Result<Artifacts> + use<>> {
    if !args.live_collision_geometry {
        return None;
    }
    let needs_meshes = !args.compare_warp.is_empty()
        || args.training.policy_build.is_some()
        || !args.training.mjlab_update.is_empty();
    let convex =
        (args.live_convex_contacts || needs_meshes || args.convex_cubin.is_some()).then(|| {
            let kernel = builds.submit(move || convex_kernel(root, args, output));
            let publication = builds.submit(move || {
                let device = Args {
                    output: output.join("convex-publication"),
                    ..args.device.clone()
                };
                build_resident(
                    root,
                    (&device, args.replay_stages.as_deref()),
                    "Agibot089ConvexPublication",
                    "convex_publication_owners.cuh",
                    &["convex_publication_resident.cu"],
                    "convex_publication.cubin",
                    PRECISE_CUDA,
                )
            });
            (kernel, publication)
        });
    let capsule = builds.submit(move || {
        let device = Args {
            output: output.join("plane-capsule"),
            ..args.device.clone()
        };
        let replay = args
            .replay_stages
            .as_deref()
            .filter(|_| !args.warp_contact_pack);
        build_resident(
            root,
            (&device, replay),
            "Agibot089PlaneCapsule",
            "plane_capsule_owners.cuh",
            &["plane_capsule_resident.cu"],
            "plane_capsule.cubin",
            PRECISE_CUDA,
        )
    });
    Some(move || {
        Ok(Artifacts {
            capsule: capsule.finish()?,
            convex: match convex {
                Some((kernel, publication)) => Some((kernel.finish()?, publication.finish()?)),
                None => None,
            },
        })
    })
}

fn convex_kernel(root: &Path, args: &NewtonInitArgs, output: &Path) -> Result<PathBuf> {
    let kernel = match &args.convex_cubin {
        Some(path) if !args.live_convex_contacts => path.clone(),
        _ => {
            let device = Args {
                output: output.join("convex-narrowphase"),
                ..args.device.clone()
            };
            super::convex_trace::build(root, &device, args.replay_stages.as_deref())?
        }
    };
    ensure!(
        kernel.is_file(),
        "missing convex narrowphase cubin at {}",
        kernel.display()
    );
    super::machine_code::convex::check(
        &kernel,
        args.convex_cubin.is_some() || args.replay_stages.is_some(),
    )?;
    Ok(kernel.canonicalize()?)
}

pub(super) fn stage(
    source: &Path,
    target: &Path,
    artifacts: &Artifacts,
    prefix: &Path,
    publish: bool,
    snapshots: bool,
) -> Result<()> {
    use Format::{Bool, F32, I32};
    let mut zip = ZipArchive::new(fs::File::open(source)?)?;
    if has_attachments(&zip)? {
        for (name, format, width) in ATTACHMENT_INPUTS {
            write_field(&mut zip, target, name, format, &[width])?;
        }
        if snapshots || !zip.file_names().any(|name| name == "batch_ctrl.npy") {
            for (name, width) in ATTACHMENT_OUTPUTS {
                write_field(&mut zip, target, name, F32, &[SAMPLES, width])?;
            }
        }
    }
    for (name, format, shape) in [
        ("broadphase_max_blocks", I32, &[][..]),
        ("collision_enabled", Bool, &[]),
        ("geom_type", I32, &[GEOMETRIES]),
        ("geom_bodyid", I32, &[GEOMETRIES]),
        ("nxn_geom_pair_filtered", I32, &[PAIRS, 2]),
        ("nxn_pairid_filtered", I32, &[PAIRS, 2]),
        ("geom_pos", F32, &[GEOMETRIES, 3]),
        ("geom_quat", F32, &[GEOMETRIES, 4]),
        ("geom_aabb", F32, &[GEOMETRIES, 2, 3]),
        ("geom_rbound", F32, &[GEOMETRIES]),
        ("geom_margin", F32, &[GEOMETRIES]),
        ("geom_gap", F32, &[GEOMETRIES]),
        ("geom_size", F32, &[GEOMETRIES, 3]),
    ] {
        write_field(&mut zip, target, name, format, shape)?;
    }
    if snapshots {
        for (name, format, shape) in [
            ("broadphase_count", I32, &[SAMPLES][..]),
            ("broadphase_pairs", I32, &[SAMPLES, PAIRS, 4]),
            ("geom_xpos", F32, &[SAMPLES, GEOMETRIES * 3]),
            ("geom_xquat", F32, &[SAMPLES, GEOMETRIES * 4]),
            ("contact_geomcollisionid", I32, &[SAMPLES, ROWS]),
        ] {
            write_field(&mut zip, target, name, format, shape)?;
        }
    }
    if publish {
        for (name, format, shape) in [
            ("geom_condim", I32, &[GEOMETRIES][..]),
            ("geom_priority", I32, &[GEOMETRIES]),
            ("geom_friction", F32, &[GEOMETRIES, 3]),
            ("geom_solref", F32, &[GEOMETRIES, 2]),
            ("geom_solimp", F32, &[GEOMETRIES, 5]),
        ] {
            write_field(&mut zip, target, name, format, shape)?;
        }
    }
    for file in ["geometry.cubin", "broadphase.cubin"] {
        fs::copy(prefix.join(file), target.join(file))?;
    }
    fs::copy(&artifacts.capsule, target.join("plane_capsule.cubin"))?;
    if let Some((kernel, publication)) = &artifacts.convex {
        super::convex_trace::stage_geometry(&mut zip, target)?;
        fs::copy(kernel, target.join("convex_gjk.cubin"))?;
        fs::copy(publication, target.join("convex_publication.cubin"))?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use zip::{ZipWriter, write::SimpleFileOptions};

    const FRAMES: &[&str] = &[
        "site_bodyid",
        "site_pos",
        "site_quat",
        "light_bodyid",
        "light_targetbodyid",
        "light_mode",
        "light_pos",
        "light_dir",
        "site_xpos",
        "site_xquat",
        "light_xpos",
        "light_xdir",
    ];
    const BATCH: &[&str] = &[
        "batch_ctrl",
        "batch_site_xpos",
        "batch_site_xquat",
        "batch_light_xpos",
        "batch_light_xdir",
    ];

    fn check(fields: &[&str]) -> Result<bool> {
        let mut writer = ZipWriter::new(tempfile::tempfile()?);
        for field in fields {
            writer.start_file(format!("{field}.npy"), SimpleFileOptions::default())?;
        }
        has_attachments(&ZipArchive::new(writer.finish()?)?)
    }

    #[test]
    fn legacy_and_complete_attachment_groups_are_distinct() -> Result<()> {
        assert!(!check(&["geom_xpos"])?);
        assert!(!check(&["geom_xpos", "batch_ctrl"])?);
        assert!(check(FRAMES)?);
        assert!(check(&[FRAMES, BATCH].concat())?);
        Ok(())
    }

    #[test]
    fn missing_attachment_fields_cannot_downgrade_a_capture() {
        for fields in [FRAMES.to_vec(), [FRAMES, BATCH].concat()] {
            for index in 0..fields.len() {
                let mut partial = fields.clone();
                let missing = partial.remove(index);
                let error = check(&partial).unwrap_err();
                assert!(error.to_string().contains(missing), "{missing}: {error}");
            }
        }
        assert!(check(&["batch_site_xpos"]).is_err());
    }
}
