//! Run the emitted Map composition with a device-resident intermediate.

use anyhow::{Context, Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};
use toml::{Table, Value};

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct Args {
    compiler: PathBuf,
    output: PathBuf,
    #[arg(long, default_value = "sm_86")]
    cuda_arch: String,
}

fn target(root: &Path, fixture: &Path, directory: &Path) -> Result<()> {
    let builtin = root.join("crates/rumoca-phase-codegen/src/templates/cuda-ode");
    let mut manifest: Table = fs::read_to_string(builtin.join("target.toml"))?.parse()?;
    manifest.remove("partials");
    let files = manifest["files"]
        .as_array_mut()
        .context("CUDA source files")?;
    files[0]
        .as_table_mut()
        .context("CUDA source template")?
        .remove("shared_as");
    for name in ["dispatch.json", "reference.rs"] {
        let template = format!("{name}.jinja");
        fs::copy(fixture.join(&template), directory.join(&template))?;
        files.push(Value::Table(Table::from_iter([
            ("path".into(), Value::String(name.into())),
            ("template".into(), Value::String(template)),
        ])));
    }
    manifest.insert(
        "cuda_maps".into(),
        Value::Table(Table::from_iter([
            ("min_points".into(), Value::Integer(8)),
            ("block_threads".into(), Value::Integer(64)),
        ])),
    );
    fs::copy(
        builtin.join("model_ode.cu.jinja"),
        directory.join("model_ode.cu.jinja"),
    )?;
    fs::write(directory.join("target.toml"), toml::to_string(&manifest)?)?;
    Ok(())
}

fn checked(command: &mut Command) -> Result<()> {
    let result = command
        .status()
        .with_context(|| format!("start {command:?}"))?;
    ensure!(result.success(), "{command:?} exited with {result}");
    Ok(())
}

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    let compiler = args.compiler.canonicalize()?;
    let fixture = root.join("examples/benchmarks/cuda_map_stages");
    let core = super::first_allowed_core()?.to_string();
    let command = |program: &Path| {
        let mut command = Command::new("taskset");
        command
            .args(["-c", &core])
            .arg(program)
            .env("RAYON_NUM_THREADS", "1");
        command
    };
    fs::create_dir(&args.output)?;
    let output = args.output.canonicalize()?;
    let target_dir = output.join("target");
    let generated = output.join("generated");
    fs::create_dir(&target_dir)?;
    target(root, &fixture, &target_dir)?;
    checked(
        command(&compiler)
            .arg("compile")
            .arg(fixture.join("RowPipeline.mo"))
            .args(["--model", "RowPipeline", "--target"])
            .arg(&target_dir)
            .arg("-o")
            .arg(&generated),
    )?;
    let cubin = generated.join("row.cubin");
    checked(
        command(Path::new("nvcc"))
            .arg(format!("-arch={}", args.cuda_arch))
            .args(["--fmad=false", "--cubin"])
            .arg(generated.join("RowPipeline_ode.cu"))
            .arg("-o")
            .arg(&cubin),
    )?;
    let executable = output.join("reference");
    let driver = Path::new("/run/opengl-driver/lib");
    checked(
        command(Path::new("rustc"))
            .args(["--edition=2024", "-O"])
            .arg(generated.join("reference.rs"))
            .arg("-o")
            .arg(&executable),
    )?;
    let mut replay = command(Path::new("cargo"));
    if driver.join("libcuda.so.1").is_file() {
        let inherited = std::env::var_os("LD_LIBRARY_PATH").unwrap_or_default();
        let paths = std::iter::once(driver.to_owned()).chain(std::env::split_paths(&inherited));
        replay.env("LD_LIBRARY_PATH", std::env::join_paths(paths)?);
    }
    checked(
        replay
            .current_dir(root)
            .args([
                "run",
                "--locked",
                "-j1",
                "-p",
                "rumoca-exec-cuda",
                "--example",
                "cuda_map_stages",
                "--",
            ])
            .arg(generated.join("dispatch.json"))
            .arg(cubin)
            .arg(executable),
    )
}
