// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compile the ordered full-batch PPO owners next to the resident actor.

use super::{
    Args, CallPrecision, checked, compile_model, compile_with_roots, nvcc, prepare_resident_target,
};
use anyhow::Result;
use std::{fs, path::Path};

pub(super) fn build(root: &Path, args: &Args, output: &Path) -> Result<()> {
    let fixture = root.join("examples/benchmarks/agibot_speed");
    let update = output.join("update");
    fs::create_dir(&update)?;
    prepare_resident_target(
        root,
        &fixture,
        &update.join("target"),
        CallPrecision::Binary64,
        "policy_update_owners.cuh",
        &["policy_update.cu"],
    )?;
    let model = "HostedPolicyUpdate";
    if args.full_source_roots {
        compile_model(root, args, &update, &fixture, model)?;
    } else {
        compile_with_roots(
            &args.compiler,
            &update,
            &fixture,
            model,
            &[&root.join("modelica/Rumoca")],
        )?;
    }
    let generated = update.join("generated");
    checked(
        nvcc(args, &generated, None)
            .args(["--fmad=false", "--ftz=false", "--cubin"])
            .arg(generated.join("policy_update.cu"))
            .arg("-o")
            .arg(update.join("policy_update.cubin")),
    )
}
