// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Build the Modelica hardware model and its standalone Rust verifier.

use crate::{exe_name, run_status};
use anyhow::{Context, Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct Args {
    /// Path to the Rumoca compiler.
    #[arg(value_name = "rumoca-binary")]
    compiler: PathBuf,
    /// New directory for isolated Modelica sources, generated Rust and the verifier.
    #[arg(value_name = "fresh-output-directory")]
    output: PathBuf,
    /// Profile log to pass to the verifier. Repeat for multiple logs.
    #[arg(long = "profile", value_name = "log")]
    profiles: Vec<PathBuf>,
}

const SOURCES: &[&str] = &[
    "Compute/Execution/Grid.mo",
    "Compute/Execution/WarpGrid.mo",
    "Compute/Hardware/Gpu.mo",
    "Compute/Hardware/Rtx3090.mo",
    "Hardware/Gpu.mo",
    "Hardware/Rtx3090.mo",
];

fn prepare_output(root: &Path, output: &Path) -> Result<PathBuf> {
    fs::create_dir(output)
        .with_context(|| format!("create a fresh output directory at {}", output.display()))?;
    let output = output.canonicalize()?;
    let sources = output.join("src");
    fs::create_dir(&sources)?;
    let hardware = root.join("modelica/Rumoca");
    for file in SOURCES {
        let dest = sources.join(file);
        fs::create_dir_all(dest.parent().context("invalid source path")?)?;
        fs::copy(hardware.join(file), dest)
            .with_context(|| format!("stage hardware model {file}"))?;
    }
    Ok(output)
}

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    let compiler = args
        .compiler
        .canonicalize()
        .with_context(|| format!("resolve compiler {}", args.compiler.display()))?;
    let output = prepare_output(root, &args.output)?;
    let generated = output.join("generated");
    let benchmarks = root.join("examples/benchmarks/gpu_execution_time");
    fs::copy(
        benchmarks.join("ProbeGrid.mo"),
        output.join("src/ProbeGrid.mo"),
    )?;
    for (source, name) in [
        ("Hardware/Rtx3090.mo", "Rumoca.Hardware.Rtx3090"),
        ("ProbeGrid.mo", "ProbeGrid"),
    ] {
        let mut compile = Command::new(&compiler);
        compile
            .current_dir(output.join("src"))
            .args([
                "compile",
                source,
                "--source-root",
                ".",
                "--model",
                name,
                "--target",
                "rust-ode",
                "--output",
            ])
            .arg(&generated);
        run_status(compile)?;
    }
    let model = generated.join("Rumoca_Hardware_Rtx3090_ode.rs");
    ensure!(
        model.is_file(),
        "missing generated model {}",
        model.display()
    );
    fs::copy(benchmarks.join("grid.rs"), generated.join("grid.rs"))?;
    let verifier = benchmarks.join("verify.rs");
    let mut input =
        fs::File::open(&verifier).with_context(|| format!("open {}", verifier.display()))?;
    std::io::copy(
        &mut input,
        &mut fs::File::create_new(generated.join("verify.rs"))?,
    )?;

    let executable = output.join(exe_name("verify"));
    let mut rustc = Command::new("rustc");
    rustc
        .current_dir(&generated)
        .args(["--edition", "2024", "-O", "verify.rs", "-o"])
        .arg(&executable);
    run_status(rustc)?;
    let mut verify = Command::new(executable);
    verify.args(&args.profiles);
    run_status(verify)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::verify_cmd::{VerifyArgs, VerifyCommand};
    use clap::Parser;

    #[test]
    fn cli_accepts_zero_or_more_profiles_in_order() -> Result<()> {
        let mut args = vec!["xtask", "verify", "gpu-execution-time", "rumoca", "out"];
        for expected in [
            vec![],
            vec![PathBuf::from("first log"), PathBuf::from("second")],
        ] {
            let crate::Commands::Verify(VerifyArgs {
                command: VerifyCommand::GpuExecutionTime(options),
            }) = crate::Cli::try_parse_from(&args)?.command
            else {
                panic!("expected the GPU execution time verifier");
            };
            assert_eq!(options.compiler, Path::new("rumoca"));
            assert_eq!(options.output, Path::new("out"));
            assert_eq!(options.profiles, expected);
            args.extend(["--profile", "first log", "--profile", "second"]);
        }
        Ok(())
    }

    #[test]
    fn stages_only_hardware_sources_and_refuses_an_existing_directory() -> Result<()> {
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let parent = tempfile::tempdir()?;
        let output = prepare_output(&root, &parent.path().join("out"))?;
        let sources = output.join("src");
        assert_eq!(fs::read_dir(&sources)?.count(), 2);
        for name in SOURCES {
            assert_eq!(
                fs::read(sources.join(name))?,
                fs::read(root.join("modelica/Rumoca").join(name))?
            );
        }
        let existing = sources.join("Hardware/Gpu.mo");
        fs::write(&existing, "previous run")?;
        assert!(prepare_output(&root, &output).is_err());
        assert_eq!(fs::read_to_string(existing)?, "previous run");
        Ok(())
    }
}
