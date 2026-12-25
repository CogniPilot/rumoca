// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Generate shared task signals for the two MicroDuck training graphs.

use super::{Args, CallPrecision, checked, compile_with_roots, nvcc, prepare_resident_target};
use anyhow::{Context, Result};
use std::{
    fs,
    path::{Path, PathBuf},
};

// Preserve complete source files and package paths. The environment uses FlatWalking
// observations and reward while the resident solver owns integration.
const RUMOCA: &[&str] = &[
    "package.mo",
    "Collision/package.mo",
    "Collision/MeshPlane.mo",
    "Collision/PyramidalContact.mo",
    "LieGroups/package.mo",
    "LieGroups/SO3/package.mo",
    "LieGroups/SO3/Quat/package.mo",
    "LieGroups/SO3/Quat/to_DCM.mo",
    "LinearAlgebra/package.mo",
    "LinearAlgebra/SymmetricMatrix/package.mo",
    "MultiBodyLie/package.mo",
    "MultiBodyLie/Integration.mo",
    "MultiBodyLie/TreeInertia.mo",
    "ReinforcementLearning/package.mo",
    "ReinforcementLearning/VelocityTracking.mo",
];

const PACK: &[&str] = &[
    "package.mo",
    "Entities/package.mo",
    "Entities/Microduck/package.mo",
    "Entities/Microduck/ArticulatedMechanics.mo",
    "Entities/Microduck/FlatWalking.mo",
];

fn subset(source: &Path, destination: &Path, files: &[&str]) -> Result<()> {
    for name in files {
        let output = destination.join(name);
        fs::create_dir_all(output.parent().context("package directory")?)?;
        fs::copy(source.join(name), output)
            .with_context(|| format!("stage policy source {name}"))?;
    }
    Ok(())
}

fn sources(root: &Path, args: &Args, build: &Path) -> Result<[PathBuf; 3]> {
    let rumoca = root.join("modelica/Rumoca");
    let pack = root.join("modelica/packs/RumPakStd");
    let library = [
        args.msl.join("Modelica 4.1.0"),
        args.msl.join("Modelica"),
        args.msl.clone(),
    ]
    .into_iter()
    .find(|path| path.join("Icons.mo").is_file());
    let Some(library) = library.filter(|_| !args.full_source_roots) else {
        return Ok([rumoca, pack, args.msl.clone()]);
    };
    let inputs = build.join("sources");
    let paths = [
        inputs.join("Rumoca"),
        inputs.join("RumPakStd"),
        inputs.join("Modelica"),
    ];
    subset(&rumoca, &paths[0], RUMOCA)?;
    subset(&pack, &paths[1], PACK)?;
    subset(&library, &paths[2], &["package.mo", "Icons.mo"])?;
    Ok(paths)
}

pub(super) fn build(root: &Path, args: &Args, output: &Path) -> Result<()> {
    let fixture = root.join("examples/benchmarks/microduck_training");
    let build = output.join("microduck");
    fs::create_dir(&build)?;
    prepare_resident_target(
        root,
        &fixture,
        &build.join("target"),
        CallPrecision::Binary64,
        "microduck_policy_owners.cuh",
        &["microduck_policy.cu"],
    )?;
    let paths = sources(root, args, &build)?;
    compile_with_roots(
        &args.compiler,
        &build,
        &fixture,
        "MicroDuckPolicySignals",
        &paths.each_ref().map(|p| p.as_path()),
    )?;
    let generated = build.join("generated");
    checked(
        nvcc(args, &generated, None)
            .args(["--fmad=false", "--ftz=false", "--cubin"])
            .arg(generated.join("microduck_policy.cu"))
            .arg("-o")
            .arg(output.join("microduck_policy.cubin")),
    )
}
