// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Build the ordered mass product probe with the resident Newton arithmetic.

use super::{Args, checked, newton_init};
use anyhow::{Context, Result};
use std::{
    num::NonZeroUsize,
    path::{Path, PathBuf},
    process::Command,
};

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct MassLayoutArgs {
    #[command(flatten)]
    device: Args,
    /// Captured mass product inputs for the layout comparison.
    #[arg(long, required_if_eq("check", "true"), requires = "check")]
    fixture: Option<PathBuf>,
    /// Number of independent worlds in the comparison.
    #[arg(long, required_if_eq("check", "true"), requires = "check")]
    worlds: Option<NonZeroUsize>,
}

pub(super) fn run(root: &Path, args: &MassLayoutArgs) -> Result<()> {
    let fixture = args
        .fixture
        .as_deref()
        .map(Path::canonicalize)
        .transpose()
        .context("resolve mass layout fixture")?;
    let cubin = newton_init::build_resident(
        root,
        (&args.device, None),
        "Agibot089NewtonRows",
        "newton_init_owners.cuh",
        &["mass_layout.cu"],
        "mass_layout.cubin",
        newton_init::PRECISE_CUDA,
    )?;
    if args.device.check {
        let worlds = args.worlds.context("--check requires --worlds")?;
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
                    "mass_layout",
                    "--",
                ])
                .arg(&cubin)
                .arg(fixture.context("--check requires --fixture")?)
                .arg(worlds.to_string()),
        )?;
    }
    println!("{}", cubin.display());
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::benchmark_cmd::cuda_radix::CudaCommand;
    use crate::verify_cmd::{VerifyArgs, VerifyCommand};
    use clap::Parser;

    fn parse(extra: &[&str]) -> Result<MassLayoutArgs> {
        let base = [
            "xtask",
            "verify",
            "cuda-mass-layout",
            "rumoca",
            "msl",
            "out",
            "--cccl-include",
            "cccl",
            "--cudart-dir",
            "runtime",
        ];
        let cli = crate::Cli::try_parse_from(base.into_iter().chain(extra.iter().copied()))?;
        let crate::Commands::Verify(VerifyArgs {
            command: VerifyCommand::Cuda(CudaCommand::MassLayout(args)),
        }) = cli.command
        else {
            panic!("expected the mass layout probe");
        };
        Ok(args)
    }

    #[test]
    fn compile_only_or_check_with_complete_inputs() -> Result<()> {
        assert!(!parse(&[])?.device.check);
        let args = parse(&["--check", "--fixture", "trace-0", "--worlds", "369"])?;
        assert!(args.device.check);
        assert_eq!(args.fixture.as_deref(), Some(Path::new("trace-0")));
        assert_eq!(args.worlds, NonZeroUsize::new(369));
        Ok(())
    }

    #[test]
    fn reject_incomplete_or_empty_comparisons() {
        for invalid in [
            &["--check", "--fixture", "trace-0"][..],
            &["--check", "--worlds", "369"],
            &["--fixture", "trace-0", "--worlds", "369"],
            &["--check", "--fixture", "trace-0", "--worlds", "0"],
        ] {
            assert!(parse(invalid).is_err(), "{invalid:?}");
        }
    }
}
