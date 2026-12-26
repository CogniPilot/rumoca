// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Native convex narrowphase checks using an archived Warp GJK oracle.

use super::{
    Format, NewtonInitArgs, PRECISE_CUDA, SAMPLES, ZipArchive, build_resident, checked,
    compile_kernel, env, fs, generate_resident, write_field,
};
use anyhow::{Context, Result, ensure};
use std::{
    path::{Path, PathBuf},
    process::Command,
};

const MODEL: &str = "Agibot089ConvexManifold";
const OWNERS: &str = "convex_gjk_owners.cuh";
const SOURCE: &str = "convex_gjk_resident.cu";
const ARTIFACT: &str = "convex_gjk.cubin";

pub(super) fn build(root: &Path, device: &super::Args, replay: Option<&Path>) -> Result<PathBuf> {
    build_resident(
        root,
        (device, replay),
        MODEL,
        OWNERS,
        &[SOURCE],
        ARTIFACT,
        PRECISE_CUDA,
    )
}

pub(super) fn verify(root: &Path, args: &NewtonInitArgs) -> Result<()> {
    ensure!(
        !args.gradient && !args.full_solve && args.live.convex_cubin.is_none(),
        "convex GJK checks precede the full Newton replay"
    );
    let device = &args.device;
    let cubin = if let Some(path) = &args.replay_cubin {
        fs::create_dir(&device.output)?;
        path.canonicalize()?
    } else {
        let output = generate_resident(
            root,
            device,
            MODEL,
            OWNERS,
            &[SOURCE],
            args.live.convex_local_bytes,
        )?;
        compile_kernel(device, &output, SOURCE, ARTIFACT, PRECISE_CUDA)?
    };
    super::machine_code::convex::check(&cubin, args.replay_cubin.is_some())?;
    let output = device.output.canonicalize()?;
    let mut captures = args.trace.clone();
    if let [python, xml] = args.compare_convex_boxes.as_slice() {
        let boxes = output.join("warp-boxes.npz");
        checked(
            Command::new(python)
                .arg(root.join("examples/benchmarks/agibot_speed/convex_gjk_reference.py"))
                .arg(xml)
                .arg(&boxes)
                .arg("--box-probes"),
        )?;
        captures.push(boxes);
    }
    for (index, source) in captures.iter().enumerate() {
        let target = output.join(format!("trace-{index}"));
        stage(source, &target).with_context(|| format!("read {}", source.display()))?;
        println!(
            "Verifying convex GJK, EPA and manifolds for {}",
            source.display()
        );
        let paths = env::var_os("LD_LIBRARY_PATH").unwrap_or_default();
        let paths =
            std::iter::once(device.cudart_dir.canonicalize()?).chain(env::split_paths(&paths));
        checked(
            Command::new("cargo")
                .current_dir(root)
                .args([
                    "run",
                    "--locked",
                    "--profile",
                    "msl-fast",
                    "-p",
                    "rumoca-exec-cuda",
                    "--example",
                    "sonic_convex_gjk",
                    "--",
                ])
                .args(args.replay.limits())
                .env("LD_LIBRARY_PATH", env::join_paths(paths)?)
                .arg(&cubin)
                .arg(&target),
        )?;
    }
    Ok(())
}

fn stage(source: &Path, target: &Path) -> Result<()> {
    use Format::{F32, I32};
    const GEOMETRIES: usize = 66;
    const PAIRS: usize = 1799;
    fs::create_dir(target)?;
    let mut zip = ZipArchive::new(fs::File::open(source)?)?;
    for (name, format, shape) in [
        ("broadphase_count", I32, &[SAMPLES][..]),
        ("broadphase_pairs", I32, &[SAMPLES, PAIRS, 4]),
        ("geom_xpos", F32, &[SAMPLES, 3 * GEOMETRIES]),
        ("geom_xquat", F32, &[SAMPLES, 4 * GEOMETRIES]),
        ("geom_type", I32, &[GEOMETRIES]),
        ("geom_size", F32, &[GEOMETRIES, 3]),
        ("geom_margin", F32, &[GEOMETRIES]),
        ("geom_gap", F32, &[GEOMETRIES]),
        ("convex_phase", F32, &[SAMPLES, PAIRS, 65]),
        ("convex_epa", F32, &[SAMPLES, PAIRS, 33]),
        ("contact_count", I32, &[SAMPLES]),
        ("contact_geom", I32, &[SAMPLES, 896]),
        ("contact_geomcollisionid", I32, &[SAMPLES, 448]),
        ("contact_dist", F32, &[SAMPLES, 448]),
        ("contact_pos", F32, &[SAMPLES, 1344]),
        ("contact_frame", F32, &[SAMPLES, 4032]),
    ] {
        write_field(&mut zip, target, name, format, shape)?;
    }
    stage_geometry(&mut zip, target)
}

pub(super) fn stage_geometry(zip: &mut ZipArchive<fs::File>, target: &Path) -> Result<()> {
    use Format::{F32, I32};
    const MESHES: usize = 20;
    const GEOMETRIES: usize = 66;
    for (name, format, shape) in [
        ("geom_dataid", I32, &[1, GEOMETRIES][..]),
        ("mesh_vertadr", I32, &[MESHES]),
        ("mesh_vertnum", I32, &[MESHES]),
        ("mesh_graphadr", I32, &[MESHES]),
        ("mesh_vert", F32, &[1154, 3]),
        ("mesh_graph", I32, &[16870]),
        ("mesh_polyadr", I32, &[MESHES]),
        ("mesh_polynum", I32, &[MESHES]),
        ("mesh_polynormal", F32, &[2052, 3]),
        ("mesh_polyvertadr", I32, &[2052]),
        ("mesh_polyvertnum", I32, &[2052]),
        ("mesh_polyvert", I32, &[6328]),
        ("mesh_polymapadr", I32, &[1154]),
        ("mesh_polymapnum", I32, &[1154]),
        ("mesh_polymap", I32, &[6328]),
        ("ccd_tolerance", F32, &[1]),
    ] {
        write_field(zip, target, name, format, shape)?;
    }
    Ok(())
}
