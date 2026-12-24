use anyhow::{Context, Result, ensure};
use clap::Args;
use sha2::{Digest, Sha256};
use std::env;
use std::ffi::OsString;
use std::fs::{self, File};
use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::Command;
use std::time::Instant;
use toml::{Table, Value};

const NIX_CUDA_DRIVER: &str = "/run/opengl-driver/lib";

#[derive(Args, Clone, Debug, PartialEq, Eq)]
pub(crate) struct MicroduckCudaArgs {
    compiler: PathBuf,
    modelica_standard_library: PathBuf,
    output: PathBuf,
    /// Run both pinned scenes against MuJoCo Warp on an RTX 3090.
    #[arg(long, requires = "python")]
    compare_warp: bool,
    /// Build the implicit integration solver for the pinned flat Pollen task.
    #[arg(long, conflicts_with = "compare_warp")]
    implicit_kernel: bool,
    /// CUDA architecture for the standalone free replay.
    #[arg(long, default_value = "sm_86")]
    cuda_arch: String,
    /// CUDA compiler provided by the Nix CUDA shell.
    #[arg(long, default_value = "nvcc")]
    nvcc: OsString,
    /// Python with the pinned MuJoCo Warp packages, used for comparison only.
    #[arg(long, requires = "compare_warp")]
    python: Option<PathBuf>,
    /// Previous gate.json from the same GPU runner.
    #[arg(long, requires = "compare_warp")]
    baseline: Option<PathBuf>,
}

struct Benchmark {
    compiler: PathBuf,
    msl: PathBuf,
    library: PathBuf,
    gate: PathBuf,
    free_fixture: PathBuf,
    training: PathBuf,
    cuda_template: PathBuf,
    nvcc: OsString,
    arch: String,
}

#[derive(Clone, Copy)]
enum CudaTarget {
    Free,
    Contact,
    Implicit,
}

fn checked(command: &mut Command) -> Result<()> {
    let status = command
        .status()
        .with_context(|| format!("start {command:?}"))?;
    ensure!(status.success(), "{command:?} exited with {status}");
    Ok(())
}

fn log(command: &mut Command, path: &Path) -> Result<()> {
    let file = File::create(path)?;
    command.stdout(file.try_clone()?).stderr(file);
    checked(command).with_context(|| format!("see {}", path.display()))
}

fn cuda_runtime(command: &mut Command) -> Result<&mut Command> {
    command.env("CUDA_VISIBLE_DEVICES", "0");
    let driver = Path::new(NIX_CUDA_DRIVER);
    if driver.join("libcuda.so.1").exists() {
        let previous = env::var_os("LD_LIBRARY_PATH").unwrap_or_default();
        let paths = std::iter::once(driver.to_owned()).chain(env::split_paths(&previous));
        command.env("LD_LIBRARY_PATH", env::join_paths(paths)?);
    }
    Ok(command)
}

fn hash(path: &Path) -> Result<String> {
    let mut digest = Sha256::new();
    std::io::copy(&mut File::open(path)?, &mut digest)?;
    Ok(format!("{:x}", digest.finalize()))
}

fn verify_checksums(dir: &Path) -> Result<()> {
    for line in fs::read_to_string(dir.join("SHA256SUMS"))?.lines() {
        let (expected, name) = line.split_once("  ").context("invalid SHA256SUMS row")?;
        let path = dir.join(name);
        ensure!(
            hash(&path)? == expected,
            "checksum mismatch for {}",
            path.display()
        );
    }
    Ok(())
}

impl Benchmark {
    fn stage_target(&self, target: &Path, variant: CudaTarget) -> Result<()> {
        fs::create_dir(target)?;
        let mut manifest: Table =
            fs::read_to_string(self.cuda_template.join("target.toml"))?.parse()?;
        manifest.remove("partials");
        manifest.insert("call_precision".into(), Value::String("f32".into()));
        manifest.insert("cuda_packed_calls".into(), Value::Boolean(true));
        manifest["capabilities"]["tensor"]["dtypes"]
            .as_array_mut()
            .context("CUDA tensor dtypes")?
            .push(Value::String("f32".into()));
        let files = manifest
            .get_mut("files")
            .and_then(Value::as_array_mut)
            .context("CUDA target files")?;
        let source = files
            .first_mut()
            .and_then(Value::as_table_mut)
            .context("CUDA source artifact")?;
        source.remove("shared_as");
        let mut profile: Table = fs::read_to_string(self.gate.join("gpu_profile.toml"))?.parse()?;
        if !matches!(variant, CudaTarget::Contact) {
            profile
                .get_mut("specialization")
                .and_then(Value::as_table_mut)
                .context("CUDA specialization table")?
                .insert("tile_bytes".into(), Value::Integer(4096));
        }
        match variant {
            CudaTarget::Implicit => {
                let name = "implicit_solve.cu.jinja";
                source.insert("template".into(), Value::String(name.into()));
                fs::copy(self.training.join(name), target.join(name))?;
            }
            CudaTarget::Free => {
                source.insert(
                    "template".into(),
                    Value::String("free_replay.cu.jinja".into()),
                );
                let bindings = fs::read_to_string(self.free_fixture.join("bindings.jinja"))?;
                let arithmetic = fs::read_to_string(self.free_fixture.join("free_step.cuh"))?;
                let sequence = fs::read_to_string(self.free_fixture.join("sequence.jinja"))?;
                fs::write(
                    target.join("free_replay.cu.jinja"),
                    format!(
                        "{{% extends \"cuda-model-ode.cu.jinja\" %}}\n{{% block cuda_periodic_execution %}}\n{bindings}{{% raw %}}\n{arithmetic}\n{{% endraw %}}\n{sequence}{{% endblock %}}\n"
                    ),
                )?;
            }
            CudaTarget::Contact => {
                fs::copy(
                    self.cuda_template.join("model_ode.cu.jinja"),
                    target.join("model_ode.cu.jinja"),
                )?;
                fs::copy(
                    self.gate.join("gpu_layout.h.jinja"),
                    target.join("gpu_layout.h.jinja"),
                )?;
                files.push(Value::Table(Table::from_iter([
                    ("path".into(), Value::String("layout.h".into())),
                    (
                        "template".into(),
                        Value::String("gpu_layout.h.jinja".into()),
                    ),
                ])));
            }
        }
        manifest.extend(profile);
        fs::write(
            target.join("target.toml"),
            toml::to_string_pretty(&manifest)?,
        )?;
        Ok(())
    }

    fn compile(&self, dir: &Path, model: &str, src: &Path) -> Result<()> {
        let path = dir.join("export.log");
        let start = Instant::now();
        let threads = env::var_os("RAYON_NUM_THREADS").unwrap_or_else(|| "2".into());
        let result = log(
            Command::new(&self.compiler)
                .env("RAYON_NUM_THREADS", threads)
                .arg("--cache-dir")
                .arg(dir.join("cache"))
                .arg("compile")
                .arg(src)
                .args(["--model", model, "--source-root"])
                .arg(self.library.join("Rumoca"))
                .arg("--source-root")
                .arg(self.library.join("packs/RumPakStd"))
                .arg("--source-root")
                .arg(&self.msl)
                .arg("--target")
                .arg(dir.join("target"))
                .arg("-o")
                .arg(dir.join("generated")),
            &path,
        );
        writeln!(
            File::options().append(true).open(path)?,
            "wall_seconds={:.3}",
            start.elapsed().as_secs_f64()
        )?;
        result
    }

    fn nvcc(&self) -> Command {
        let mut command = Command::new(&self.nvcc);
        command.arg(format!("-arch={}", self.arch));
        let nix_driver = Path::new(NIX_CUDA_DRIVER);
        if nix_driver.join("libcuda.so").exists() {
            command.arg("-L").arg(nix_driver);
        }
        command
    }

    fn build(&self, dir: &Path, model: &str, free: bool) -> Result<()> {
        fs::create_dir(dir)?;
        let variant = if free {
            CudaTarget::Free
        } else {
            CudaTarget::Contact
        };
        self.stage_target(&dir.join("target"), variant)?;
        let source = if free {
            self.free_fixture.join(format!("{model}.mo"))
        } else {
            // A top-level entry keeps the CUDA module's kernel prefix stable.
            let entry = dir.join(format!("{model}.mo"));
            fs::write(
                &entry,
                format!(
                    "model {model}\n  extends Rumoca.Benchmarks.MuJoCo.Examples.{model};\nend {model};\n"
                ),
            )?;
            entry
        };
        self.compile(dir, model, &source)?;
        self.compile_cubin(dir, model, "model.cubin")?;
        let generated = dir.join("generated");
        if !free {
            checked(
                self.nvcc()
                    .args(["--cubin", "-I"])
                    .arg(&generated)
                    .arg(self.gate.join("actions.cu"))
                    .arg("-o")
                    .arg(dir.join("actions.cubin")),
            )?;
        }
        let replay = if free { &self.free_fixture } else { &self.gate };
        checked(
            self.nvcc()
                .args([
                    "-std=c++17",
                    "-O2",
                    "--cudadevrt=none",
                    "--cudart=none",
                    "-I",
                ])
                .arg(generated)
                .arg(replay.join("replay.cpp"))
                .args(["-lcuda", "-o"])
                .arg(dir.join("replay")),
        )
    }

    fn compile_cubin(&self, dir: &Path, model: &str, artifact: &str) -> Result<()> {
        log(
            self.nvcc()
                .args(["--fmad=false", "-lineinfo", "-Xptxas=-v", "--cubin"])
                .arg(dir.join("generated").join(format!("{model}_ode.cu")))
                .arg("-o")
                .arg(dir.join(artifact)),
            &dir.join("nvcc.log"),
        )
    }

    fn build_implicit(&self, dir: &Path) -> Result<()> {
        fs::create_dir(dir)?;
        self.stage_target(&dir.join("target"), CudaTarget::Implicit)?;
        let model = "PollenImplicitSolve";
        self.compile(dir, model, &self.training.join("PollenImplicitSolve.mo"))?;
        self.compile_cubin(dir, model, "pollen-implicit.cubin")?;
        println!("{}", dir.join("pollen-implicit.cubin").display());
        Ok(())
    }

    fn replay(&self, dir: &Path, model: &str, trial: &str, free: bool) -> Result<()> {
        let mut command = Command::new(dir.join("replay"));
        cuda_runtime(&mut command)?;
        command.arg(dir.join("model.cubin")).arg(model);
        if !free {
            command.arg(dir.join("actions.cubin"));
        }
        command
            .arg(self.gate.join("fixture/commands.f32"))
            .arg("1024");
        let full_trace = dir.join(format!("{trial}.full.f32"));
        if free {
            command.arg(&full_trace);
        }
        command.arg(dir.join(format!("{trial}.f32")));
        log(&mut command, &dir.join(format!("{trial}.tsv")))?;
        if free {
            ensure!(
                fs::read(&full_trace)? == fs::read(self.free_fixture.join("reference.f32"))?,
                "{} differs from the archived position, velocity and acceleration trace",
                full_trace.display()
            );
        }
        Ok(())
    }
}

fn hardware(bench: &Benchmark, out: &Path) -> Result<()> {
    let gpu = Command::new("nvidia-smi")
        .args([
            "--id=0",
            "--query-gpu=name,driver_version",
            "--format=csv,noheader",
        ])
        .output()
        .context("identify NVIDIA device 0")?;
    ensure!(
        gpu.status.success(),
        "nvidia-smi exited with {}",
        gpu.status
    );
    ensure!(
        String::from_utf8_lossy(&gpu.stdout).starts_with("NVIDIA GeForce RTX 3090, "),
        "the pinned comparison requires an RTX 3090 as device 0"
    );
    let nvcc = Command::new(&bench.nvcc).arg("--version").output()?;
    ensure!(
        nvcc.status.success(),
        "nvcc --version exited with {}",
        nvcc.status
    );
    fs::write(out.join("hardware.txt"), [gpu.stdout, nvcc.stdout].concat())?;
    Ok(())
}

fn compare(root: &Path, bench: &Benchmark, args: &MicroduckCudaArgs) -> Result<()> {
    let out = &args.output;
    let python = args
        .python
        .as_ref()
        .context("select the MuJoCo Warp Python interpreter")?;
    hardware(bench, out)?;
    let profile = bench.gate.join("gpu_profile.toml");
    let reference = bench.free_fixture.join("reference.f32");
    let revision = super::git(root, &["rev-parse", "HEAD"])?;
    fs::write(
        out.join("manifest.txt"),
        format!(
            "revision={revision}\nfree_execution=cuda-ode-microduck\ncontact_execution=cuda-ode-packed\ncompiler_sha256={}\nprofile_sha256={}\nreference_sha256={}\n",
            hash(&bench.compiler)?,
            hash(&profile)?,
            hash(&reference)?,
        ),
    )?;
    for (scene, model, free) in [
        ("free", "MicroDuckSparseEuler", true),
        ("contact", "MuJoCoMicroDuckCollision", false),
    ] {
        let dir = out.join(scene);
        bench.build(&dir, model, free)?;
        // Five runs, each replaying both sides; the side that goes first alternates.
        let order = (1..=5).flat_map(|run| [(run, run % 2 == 1), (run, run % 2 == 0)]);
        for (run, rumoca) in order {
            if rumoca {
                bench.replay(&dir, model, &format!("rumoca-{run}"), free)?;
            } else {
                log(
                    cuda_runtime(
                        Command::new(python)
                            .arg(bench.gate.join("warp_replay.py"))
                            .arg(scene)
                            .arg(dir.join(format!("warp-{run}.f32")))
                            .env("OPENBLAS_NUM_THREADS", "1")
                            .env("OMP_NUM_THREADS", "1")
                            .env("MKL_NUM_THREADS", "1"),
                    )?,
                    &dir.join(format!("warp-{run}.log")),
                )?;
            }
        }
    }
    super::microduck_speed::check(
        super::microduck_speed::Backend::Gpu,
        out,
        args.baseline.as_deref(),
    )
}

pub(crate) fn run(root: &Path, args: MicroduckCudaArgs) -> Result<()> {
    ensure!(
        !args.compare_warp || args.cuda_arch == "sm_86",
        "comparison requires sm_86"
    );
    let benchmarks = root.join("examples/benchmarks");
    let bench = Benchmark {
        compiler: args.compiler.canonicalize()?,
        msl: args.modelica_standard_library.canonicalize()?,
        library: root.join("modelica"),
        gate: benchmarks.join("microduck_gate"),
        free_fixture: benchmarks.join("microduck_gpu"),
        training: benchmarks.join("microduck_training"),
        cuda_template: root.join("crates/rumoca-phase-codegen/src/templates/cuda-ode"),
        nvcc: args.nvcc.clone(),
        arch: args.cuda_arch.clone(),
    };
    if args.implicit_kernel {
        return bench.build_implicit(&args.output);
    }
    verify_checksums(&bench.gate.join("fixture"))?;
    verify_checksums(&bench.free_fixture)?;
    if args.compare_warp {
        fs::create_dir(&args.output)?;
        return compare(root, &bench, &args);
    }
    bench.build(&args.output, "MicroDuckSparseEuler", true)?;
    bench.replay(&args.output, "MicroDuckSparseEuler", "replay", true)?;
    print!("{}", fs::read_to_string(args.output.join("replay.tsv"))?);
    Ok(())
}
