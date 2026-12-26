// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compile the ordered full-batch PPO owners next to the resident actor.

use super::{Args, CallPrecision, checked, compile_with_roots, nvcc, prepare_resident_target};
use anyhow::Result;
use std::{fs, path::Path};

pub(super) fn build(root: &Path, args: &Args, output: &Path) -> Result<()> {
    build_horizon(root, args, output, "HostedPolicyUpdate", "update")?;
    build_horizon(root, args, output, "HostedPolicyUpdate24", "update24")
}

fn build_horizon(
    root: &Path,
    args: &Args,
    output: &Path,
    model: &str,
    directory: &str,
) -> Result<()> {
    let fixture = root.join("examples/benchmarks/agibot_speed");
    let update = output.join(directory);
    fs::create_dir(&update)?;
    prepare_resident_target(
        root,
        &fixture,
        &update.join("target"),
        CallPrecision::Binary64,
        "policy_update_owners.cuh",
        &["policy_update.cu"],
    )?;
    let rumoca = root.join("modelica/Rumoca");
    let base = fixture.join("HostedPolicyUpdate.mo");
    let mut roots = vec![rumoca.as_path()];
    if model != "HostedPolicyUpdate" {
        roots.push(&base);
    }
    if args.full_source_roots {
        roots.push(&args.msl);
    }
    compile_with_roots(&args.compiler, &update, &fixture, model, &roots)?;
    let generated = update.join("generated");
    checked(
        nvcc(args, &generated, None)
            .args(["--fmad=false", "--ftz=false", "--cubin"])
            .arg(generated.join("policy_update.cu"))
            .arg("-o")
            .arg(update.join("policy_update.cubin")),
    )
}
