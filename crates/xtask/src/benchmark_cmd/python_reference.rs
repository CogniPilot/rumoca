use anyhow::{Context, Result, ensure};
use clap::{Args, ValueEnum};
use std::{
    ffi::OsString,
    path::{Path, PathBuf},
    process::Command,
};

#[derive(Clone, Copy, Debug, Eq, PartialEq, ValueEnum)]
enum Reference {
    /// Compare the Neural ODE benchmark with JAX.
    NeuralOdeJax,
    /// Regenerate the pinned RF observations using Sionna RT.
    SionnaRt,
}

#[derive(Clone, Debug, Eq, PartialEq, Args)]
pub(crate) struct PythonReferenceArgs {
    reference: Reference,
    /// Interpreter with the selected upstream Python runtime installed.
    #[arg(long, default_value = "python3")]
    python: PathBuf,
    /// Arguments forwarded to the reference adapter after `--`.
    #[arg(last = true)]
    arguments: Vec<OsString>,
}

pub(crate) fn run(root: &Path, args: &PythonReferenceArgs) -> Result<()> {
    let script = match args.reference {
        Reference::NeuralOdeJax => "examples/benchmarks/neural_ode_jax_parity.py",
        Reference::SionnaRt => "examples/benchmarks/rf-propagation/rf-reference-v2.2.1/generate.py",
    };
    let status = Command::new(&args.python)
        .arg(root.join(script))
        .args(&args.arguments)
        .current_dir(root)
        .status()
        .with_context(|| format!("run {script} with {}", args.python.display()))?;
    ensure!(status.success(), "{script} exited with {status}");
    Ok(())
}
