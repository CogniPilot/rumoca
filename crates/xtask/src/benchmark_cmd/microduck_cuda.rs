mod archive;
mod launch;
mod training;

use super::cuda_builds::{BuildOptions, Builds, checked, stage_compiler};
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
    #[command(flatten)]
    replay: super::CudaReplayArgs,
    #[command(flatten)]
    build: BuildOptions,
    /// Run both pinned scenes against MuJoCo Warp on an RTX 3090 or 5090.
    #[arg(long, requires = "python")]
    compare_warp: bool,
    /// Isolate free-flight fusion at 1024 and 8192 worlds. Does not run the contact gate.
    #[arg(long, requires = "compare_warp", conflicts_with_all = ["baseline", "cuda_arch", "archived_contact"])]
    free_scaling: bool,
    /// Calibrate one-warp launch bounds before the paired free-flight timing runs.
    #[arg(long, requires = "free_scaling")]
    launch_bounds: bool,
    /// Verify the historical prescribed-contact binary from this local archive.
    #[arg(long, requires = "compare_warp", conflicts_with = "baseline")]
    archived_contact: Option<PathBuf>,
    /// Record and check the archive's complete trace before its timing run.
    #[arg(long, requires = "archived_contact")]
    archive_trace: bool,
    /// Build the implicit integration solver for the pinned flat Pollen task.
    #[arg(long, conflicts_with = "compare_warp")]
    implicit_kernel: bool,
    /// Verify a native walking rollout. Repeat to check multiple traces on one cubin.
    #[arg(long, conflicts_with_all = ["compare_warp", "implicit_kernel", "compile_only"])]
    walking_contact: Vec<PathBuf>,
    /// Use the generated Modelica headers from this cuda-binned build.
    #[arg(long, requires = "walking_contact")]
    binned: Option<PathBuf>,
    /// Use the walking cubin already built in OUTPUT to check additional traces.
    #[arg(long, requires = "walking_contact")]
    replay_walking: bool,
    /// Compile walking physics and servo with the full Rumoca and MSL trees.
    #[arg(long, requires = "walking_contact")]
    full_source_roots: bool,
    /// Compile the Modelica BAM controller in a fresh directory and drive the walking graph with it.
    #[arg(long, requires = "walking_contact", group = "walking_servo")]
    walking_servo_build: Option<PathBuf>,
    /// Reuse an existing Modelica BAM controller instead of compiling it.
    #[arg(long, requires = "walking_contact", group = "walking_servo")]
    walking_servo_cubin: Option<PathBuf>,
    /// Use the native task, actor and PPO update from a MicroDuck hosted policy build.
    #[arg(long, requires = "walking_servo")]
    walking_policy_build: Option<PathBuf>,
    /// Build the task, actor and PPO update in a fresh --walking-policy-build directory.
    #[arg(long, requires_all = ["walking_contact", "walking_policy_build", "cccl_include", "cudart_dir"])]
    build_walking_policy: bool,
    #[arg(long, requires = "build_walking_policy")]
    cccl_include: Option<PathBuf>,
    #[arg(long, requires = "build_walking_policy")]
    cudart_dir: Option<PathBuf>,
    /// Independent worlds per six-decision hosted walking rollout.
    #[arg(long, default_value_t = 24, requires = "walking_policy_build", value_parser = clap::value_parser!(u32).range(1..=8192))]
    walking_worlds: u32,
    /// Capture a fresh paired Warp reference in one new --walking-contact directory.
    #[arg(long, num_args = 2, value_names = ["PYTHON", "CHECKPOINT"],
        requires_all = ["walking_policy_build", "timing_samples"])]
    walking_reference: Vec<PathBuf>,
    /// Shared reset and policy seed. The default preserves the original seed-17 fixture.
    #[arg(long, default_value_t = 17, requires = "walking_reference")]
    walking_seed: u32,
    /// Run Rumoca first using a previous capture, then require the fresh Warp trace to match it.
    #[arg(long, requires = "walking_reference", value_name = "PREVIOUS_TRACE")]
    walking_native_first: Option<PathBuf>,
    /// Save the last full default Warp and nondeterministic Rumoca updates after synchronization.
    #[arg(long, requires_all = ["walking_reference", "default_warp_control", "compare_nondeterministic"])]
    walking_record_live: Option<PathBuf>,
    /// Use MJLab's step and forward graphs to avoid duplicating Warp scratch space.
    #[arg(long, requires = "walking_reference")]
    reuse_physics_graphs: bool,
    /// Also time Warp with its non-deterministic default reductions as a throughput-only comparison.
    #[arg(long, requires = "walking_reference")]
    default_warp_control: bool,
    /// Verify deterministic training first, then time nondeterministic reductions on the same cubins.
    #[arg(long, requires_all = ["walking_policy_build", "timing_samples"])]
    compare_nondeterministic: bool,
    /// Full-batch PPO passes (default 5 for a fresh reference).
    #[arg(long, requires = "walking_policy_build", value_parser = clap::value_parser!(u32).range(1..))]
    ppo_epochs: Option<u32>,
    /// Measure this many complete training updates after checking all transitions.
    #[arg(long, requires = "walking_policy_build", value_parser = clap::value_parser!(u32).range(1..))]
    timing_samples: Option<u32>,
    /// Emit the free and contact CUDA sources without running the replay.
    #[arg(long, conflicts_with_all = ["compare_warp", "implicit_kernel"])]
    compile_only: bool,
    /// Also time compilation through the GPU binaries with a fresh cache per scene.
    #[arg(long, requires = "compile_only")]
    assemble: bool,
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
    full_source_roots: bool,
    library: PathBuf,
    gate: PathBuf,
    free_fixture: PathBuf,
    training: PathBuf,
    cuda_template: PathBuf,
    newton: PathBuf,
    nvcc: OsString,
    arch: String,
}

#[derive(Clone, Copy)]
enum CudaTarget {
    Free,
    Contact,
    Implicit,
    Walking,
    Newton,
    Servo,
}

fn log(command: &mut Command, path: &Path) -> Result<()> {
    let file = File::create(path)?;
    command.stdout(file.try_clone()?).stderr(file);
    checked(command).with_context(|| format!("see {}", path.display()))
}

pub(super) fn cuda_runtime(command: &mut Command) -> Result<&mut Command> {
    // Keep the caller’s visibility mask. Ordinal zero may be a different physical device.
    let driver = Path::new(NIX_CUDA_DRIVER);
    if driver.join("libcuda.so.1").exists() {
        let previous = env::var_os("LD_LIBRARY_PATH").unwrap_or_default();
        let paths = std::iter::once(driver.to_owned()).chain(env::split_paths(&previous));
        command.env("LD_LIBRARY_PATH", env::join_paths(paths)?);
    }
    Ok(command)
}

pub(super) fn hash(path: &Path) -> Result<String> {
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
    fn stage_walking_template(&self, target: &Path, variant: CudaTarget) -> Result<&'static str> {
        let shared = &self.newton;
        let (name, owners) = match variant {
            CudaTarget::Servo => ("walking_servo.cu.jinja", "walking_servo_owners.cuh.jinja"),
            CudaTarget::Newton => ("walking_newton.cu.jinja", "walking_newton_owners.cuh.jinja"),
            _ => (
                "walking_contact.cu.jinja",
                "walking_contact_owners.cuh.jinja",
            ),
        };
        let mut parts = vec![
            shared.join("resident_operators.cuh.jinja"),
            self.training.join(owners),
            shared.join("resident_owner_bindings.cuh.jinja"),
        ];
        if matches!(variant, CudaTarget::Newton) {
            for group in [
                "cooperative_search",
                "row_update",
                "gradient_update",
                "gradient_scatter",
                "convergence",
                "line",
            ] {
                parts.push(shared.join(format!("newton_{group}_owners.cuh.jinja")));
                parts.push(shared.join("resident_owner_bindings.cuh.jinja"));
            }
            parts.push(shared.join("newton_dense_factor.cuh.jinja"));
            parts.push(shared.join("newton_line_resident.cu.jinja"));
            parts.push(shared.join("newton_binned_warp.cuh.jinja"));
        }
        if matches!(variant, CudaTarget::Walking | CudaTarget::Newton) {
            parts.push(self.training.join("walking_apply.cuh.jinja"));
        }
        parts.push(self.training.join(name));
        let body = parts
            .iter()
            .map(fs::read_to_string)
            .collect::<Result<Vec<_>, _>>()?;
        fs::write(target.join(name), body.join("\n"))?;
        Ok(name)
    }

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
            CudaTarget::Walking | CudaTarget::Newton | CudaTarget::Servo => {
                let name = self.stage_walking_template(target, variant)?;
                source.insert("template".into(), Value::String(name.into()));
                profile["specialization"]["integer_deployment"] = Value::String("wide".into());
            }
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
        let roots = if matches!(
            model,
            "MicroDuckWalkingContact" | "MicroDuckWalkingNewton" | "MicroDuckWalkingServo"
        ) {
            super::cuda_radix::resident_sources::walking(
                &self.library,
                dir,
                &self.msl,
                model,
                self.full_source_roots,
            )?
        } else {
            vec![
                self.library.join("Rumoca"),
                self.library.join("packs/RumPakStd"),
                self.msl.clone(),
            ]
        };
        let entry = super::cuda_radix::resident_sources::local_entry(
            src,
            dir,
            roots.first().map(PathBuf::as_path),
        )?;
        let mut command = stage_compiler(&self.compiler);
        command
            .arg("--cache-dir")
            .arg(dir.join("cache"))
            .arg("compile")
            .arg(entry)
            .args(["--model", model]);
        for root in roots {
            command.arg("--source-root").arg(root);
        }
        let result = log(
            command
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

    fn compile_scene(&self, dir: &Path, model: &str, free: bool) -> Result<()> {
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
        let start = Instant::now();
        self.compile(dir, model, &source)?;
        let scene = if free { "free" } else { "contact" };
        println!(
            "microduck/{scene} compile {:.3} s",
            start.elapsed().as_secs_f64()
        );
        Ok(())
    }

    fn build(&self, dir: &Path, model: &str, free: bool) -> Result<()> {
        self.compile_scene(dir, model, free)?;
        self.compile_cubin(dir, model, "model.cubin")?;
        if free {
            return Ok(());
        }
        let generated = dir.join("generated");
        checked(
            self.nvcc()
                .args(["--cubin", "-I"])
                .arg(&generated)
                .arg(self.gate.join("actions.cu"))
                .arg("-o")
                .arg(dir.join("actions.cubin")),
        )?;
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
                .arg(self.gate.join("replay.cpp"))
                .args(["-lcuda", "-o"])
                .arg(dir.join("replay")),
        )
    }

    fn compile_cubin(&self, dir: &Path, model: &str, artifact: &str) -> Result<()> {
        self.compile_variant(dir, model, artifact, launch::Bound::Default)
    }

    fn compile_variant(
        &self,
        dir: &Path,
        model: &str,
        artifact: &str,
        bound: launch::Bound,
    ) -> Result<()> {
        let mut nvcc = self.nvcc();
        let log_path = match bound {
            launch::Bound::Default => dir.join("nvcc.log"),
            launch::Bound::ThreadsOnly => {
                nvcc.arg("-DRMC_SEQUENCE_THREADS_ONLY");
                dir.join("nvcc-threads-only.log")
            }
            launch::Bound::Minimum(blocks) => {
                nvcc.arg(format!("-DRMC_SEQUENCE_MIN_BLOCKS={blocks}"));
                dir.join(format!("nvcc-{blocks}.log"))
            }
        };
        if matches!(model, "MicroDuckWalkingContact" | "MicroDuckWalkingNewton") {
            super::cuda_builds::split_compile(&mut nvcc);
            nvcc.arg("-DRMC_CUDA_KEEP_LONG_FOLDS");
        }
        log(
            nvcc.args(["--fmad=false", "-lineinfo", "-Xptxas=-v", "--cubin"])
                .arg(dir.join("generated").join(format!("{model}_ode.cu")))
                .arg("-o")
                .arg(dir.join(artifact)),
            &log_path,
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

    fn build_newton(&self, root: &Path, args: &MicroduckCudaArgs) -> Result<()> {
        let solver = args.output.join("newton");
        fs::create_dir(&solver)?;
        let model = "MicroDuckWalkingNewton";
        self.stage_target(&solver.join("target"), CudaTarget::Newton)?;
        super::compile_cuda_scene(
            "microduck/walking-newton",
            true,
            || {
                self.compile(&solver, model, &self.training.join(format!("{model}.mo")))?;
                Self::stage_gradient_headers(root, args)
            },
            || self.compile_cubin(&solver, model, "walking-newton.cubin"),
        )
    }

    fn build_walking(&self, root: &Path, args: &MicroduckCudaArgs) -> Result<Option<PathBuf>> {
        let dir = &args.output;
        if !args.replay_walking {
            fs::create_dir(dir)?;
        }
        let policy = training::new_policy(self, args)?;
        let mut builds = Builds::default();
        builds.prefetch_toolkit(&args.build, Path::new(&self.nvcc));
        let servo = builds.submit(|| self.build_servo(args));
        let mut jobs = Vec::new();
        if !args.replay_walking {
            jobs.push(builds.submit(|| self.build_newton(root, args)));
            jobs.push(builds.submit(|| {
                let model = "MicroDuckWalkingContact";
                self.stage_target(&dir.join("target"), CudaTarget::Walking)?;
                super::compile_cuda_scene(
                    "microduck/walking-contact",
                    true,
                    || self.compile(dir, model, &self.training.join(format!("{model}.mo"))),
                    || self.compile_cubin(dir, model, "walking-contact.cubin"),
                )
            }));
        }
        if let Some(policy) = &policy {
            jobs.extend(super::cuda_radix::submit_walking(
                &mut builds,
                root,
                policy,
                &policy.output,
            ));
        }
        builds.run(&args.build, self.full_source_roots);
        for job in jobs {
            job.finish()?;
        }
        servo.finish()
    }

    fn build_servo(&self, args: &MicroduckCudaArgs) -> Result<Option<PathBuf>> {
        if let Some(servo) = &args.walking_servo_build {
            fs::create_dir(servo)?;
            self.stage_target(&servo.join("target"), CudaTarget::Servo)?;
            let model = "MicroDuckWalkingServo";
            super::compile_cuda_scene(
                "microduck/walking-servo",
                true,
                || self.compile(servo, model, &self.training.join(format!("{model}.mo"))),
                || self.compile_cubin(servo, model, "walking-servo.cubin"),
            )?;
            Ok(Some(servo.join("walking-servo.cubin")))
        } else {
            Ok(args.walking_servo_cubin.clone())
        }
    }

    fn verify_walking_contact(&self, root: &Path, args: &MicroduckCudaArgs) -> Result<()> {
        training::validate(args)?;
        let start = Instant::now();
        let servo = self.build_walking(root, args)?;
        println!(
            "Walking CUDA build {:.3} s (excludes prebuilt inputs, reference and replay)",
            start.elapsed().as_secs_f64()
        );
        println!(
            "Walking cubin SHA-256 {}",
            hash(&args.output.join("walking-contact.cubin"))?
        );
        let newton = args.output.join("newton/walking-newton.cubin");
        if newton.is_file() {
            println!("Newton cubin SHA-256 {}", hash(&newton)?);
        }
        if let Some(dir) = &args.walking_record_live {
            fs::create_dir(dir)?;
        }
        for trace in &args.walking_contact {
            let staged = args
                .walking_native_first
                .as_deref()
                .map(|source| training::stage_prior(source, trace))
                .transpose()?;
            if let Some(snapshot) = &staged {
                let mut replay = args.clone();
                replay.walking_reference.clear();
                let build = args
                    .walking_policy_build
                    .as_deref()
                    .context("missing walking policy")?;
                let servo = servo.as_deref().context("missing walking servo")?;
                training::prepare(self, &replay, snapshot.path(), build, servo)?;
                Self::measure_walking(&replay, snapshot.path(), Some(servo))?;
            }
            if let Some(build) = &args.walking_policy_build {
                let servo = servo
                    .as_deref()
                    .context("walking policy needs a BAM servo")?;
                training::prepare(self, args, trace, build, servo)?;
            }
            println!("Walking reference {}", trace.display());
            if let Some(snapshot) = &staged {
                training::verify_prior(snapshot.path(), trace, args.compare_nondeterministic)?;
            } else {
                Self::measure_walking(args, trace, servo.as_deref())?;
            }
            if let Some(dir) = &args.walking_record_live {
                let native = staged
                    .as_ref()
                    .map_or(trace.as_path(), |prior| prior.path());
                training::seal_capture(args, dir, trace, native)?;
            }
            if let Some(count) = args.timing_samples {
                training::report(trace, count, args)?;
            }
        }
        Ok(())
    }

    fn measure_walking(args: &MicroduckCudaArgs, trace: &Path, servo: Option<&Path>) -> Result<()> {
        Self::replay_walking(args, trace, servo, false)?;
        if args.compare_nondeterministic {
            Self::replay_walking(args, trace, servo, true)?;
        }
        Ok(())
    }

    fn stage_gradient_headers(root: &Path, args: &MicroduckCudaArgs) -> Result<()> {
        let binned = args
            .binned
            .clone()
            .unwrap_or_else(|| args.output.with_file_name("binned"));
        super::cuda_radix::binned::stage_gradient_headers(
            root,
            &binned,
            &args.output.join("newton/generated"),
        )
    }

    fn replay_walking(
        args: &MicroduckCudaArgs,
        trace: &Path,
        servo: Option<&Path>,
        atomic: bool,
    ) -> Result<()> {
        let mut run = Command::new("cargo");
        run.args([
            "run",
            "--quiet",
            "--locked",
            "--profile",
            "msl-fast",
            "-p",
            "rumoca-exec-cuda",
            "--example",
            "microduck_walking_contact",
            "--",
        ]);
        args.replay.append(&mut run, args.walking_worlds);
        let newton = args.output.join("newton/walking-newton.cubin");
        if newton.is_file() {
            run.arg("--walking-newton").arg(newton);
        }
        if atomic {
            run.arg("--atomic-scatter");
            if let Some(dir) = &args.walking_record_live {
                run.arg("--walking-record-live").arg(dir.join("rumoca"));
            }
        }
        run.arg(args.output.join("walking-contact.cubin"))
            .arg(trace)
            .args(servo);
        if let Some(build) = &args.walking_policy_build {
            run.arg(build)
                .arg(args.timing_samples.unwrap_or(0).to_string());
        }
        checked(cuda_runtime(&mut run)?)
    }

    fn replay(
        &self,
        dir: &Path,
        model: &str,
        trial: &str,
        free: bool,
        scaling: Option<(usize, &str)>,
    ) -> Result<()> {
        let mut command = if free {
            let mut cargo = Command::new("cargo");
            cargo.args([
                "run",
                "--quiet",
                "--locked",
                "--profile",
                "msl-fast",
                "-p",
                "rumoca-exec-cuda",
                "--example",
                "microduck_free",
                "--",
            ]);
            cargo
        } else {
            Command::new(dir.join("replay"))
        };
        cuda_runtime(&mut command)?;
        command.arg(dir.join("model.cubin")).arg(model);
        if !free {
            command.arg(dir.join("actions.cubin"));
        }
        command
            .arg(self.gate.join("fixture/commands.f32"))
            .arg(scaling.map_or(1024, |(worlds, _)| worlds).to_string());
        let full_trace = dir.join(format!("{trial}.full.f32"));
        if free {
            command.arg(&full_trace);
        }
        command.arg(dir.join(format!("{trial}.f32")));
        if let Some((_, mode)) = scaling {
            command.arg(mode);
        }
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

/// The point between the major and the minor number of a CUDA compute
/// capability as `nvidia-smi` prints it, "8.6". A decimal point of a version,
/// not a separator of a Modelica name.
const COMPUTE_CAPABILITY_POINT: char = '.';

/// The major and minor number of a compute capability such as "8.6".
fn compute_capability(text: &str) -> Result<(u16, u8)> {
    let (major, minor) = text
        .trim()
        .split_once(COMPUTE_CAPABILITY_POINT)
        .context("invalid compute capability")?;
    let major = major.parse::<u16>()?;
    let minor = minor.parse::<u8>()?;
    ensure!(major > 0 && minor < 10, "invalid compute capability");
    Ok((major, minor))
}

fn native_arch(description: &str) -> Result<String> {
    ensure!(
        description.trim().lines().count() == 1,
        "expected a single GPU"
    );
    let (_, capability) = description
        .trim()
        .rsplit_once(',')
        .context("missing compute capability")?;
    let (major, minor) = compute_capability(capability)?;
    Ok(format!("sm_{major}{minor}"))
}

fn pinned_target(description: &str, requested: &str) -> Result<bool> {
    let arch = native_arch(description)?;
    let model = description
        .split_once(',')
        .context("missing NVIDIA device name")?
        .0
        .trim();
    Ok(requested == arch
        && matches!(
            (model, arch.as_str()),
            ("NVIDIA GeForce RTX 3090", "sm_86") | ("NVIDIA GeForce RTX 5090", "sm_120")
        ))
}

fn hardware(bench: &mut Benchmark, out: &Path, native: bool) -> Result<()> {
    let uuid = super::robot_study::machine::device_uuid()?;
    let gpu = Command::new("nvidia-smi")
        .arg("--id")
        .arg(uuid)
        .args([
            "--query-gpu=name,driver_version,compute_cap",
            "--format=csv,noheader",
        ])
        .output()
        .context("identify selected NVIDIA device")?;
    ensure!(
        gpu.status.success(),
        "nvidia-smi exited with {}",
        gpu.status
    );
    let description = std::str::from_utf8(&gpu.stdout)?;
    if native {
        bench.arch = native_arch(description)?;
        println!(
            "Free replay targeting {} on {}",
            bench.arch,
            description.trim()
        );
    } else {
        ensure!(
            pinned_target(description, &bench.arch)?,
            "select a matching GPU and --cuda-arch for the comparison (RTX 3090 sm_86, RTX 5090 sm_120)"
        );
    }
    let nvcc = Command::new(&bench.nvcc).arg("--version").output()?;
    ensure!(
        nvcc.status.success(),
        "nvcc --version exited with {}",
        nvcc.status
    );
    fs::write(out.join("hardware.txt"), [gpu.stdout, nvcc.stdout].concat())?;
    Ok(())
}

fn paired_trials(
    bench: &Benchmark,
    dir: &Path,
    python: &Path,
    scene: &str,
    model: &str,
    scaling: Option<usize>,
) -> Result<()> {
    let order = (1..=5).flat_map(|run| [(run, run % 2 == 1), (run, run % 2 == 0)]);
    for (run, rumoca) in order {
        if rumoca {
            bench.replay(
                dir,
                model,
                &format!("rumoca-{run}"),
                scene == "free",
                scaling.map(|worlds| (worlds, "--compare-fusion")),
            )?;
            continue;
        }
        let reference = |zero_rows: bool| {
            let prefix = if zero_rows { "warp-zero" } else { "warp" };
            let mut command = Command::new(python);
            command
                .arg(bench.gate.join("warp_replay.py"))
                .arg(scene)
                .arg(dir.join(format!("{prefix}-{run}.f32")))
                .arg(scaling.unwrap_or(1024).to_string())
                .env("OPENBLAS_NUM_THREADS", "1")
                .env("OMP_NUM_THREADS", "1")
                .env("MKL_NUM_THREADS", "1");
            if zero_rows {
                command.arg("--zero-constraints");
            }
            log(
                cuda_runtime(&mut command)?,
                &dir.join(format!("{prefix}-{run}.log")),
            )
        };
        if scaling.is_some() {
            reference(run % 2 == 0)?;
            reference(run % 2 != 0)?;
        } else {
            reference(false)?;
        }
    }
    Ok(())
}

fn compare(root: &Path, bench: &mut Benchmark, args: &MicroduckCudaArgs) -> Result<()> {
    let out = &args.output;
    let python = args
        .python
        .as_ref()
        .context("select the MuJoCo Warp Python interpreter")?;
    hardware(bench, out, args.free_scaling)?;
    if let Some(path) = &args.archived_contact {
        return archive::compare(path, python, out, args.archive_trace);
    }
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
    if args.free_scaling {
        let model = "MicroDuckSparseEuler";
        let build = out.join("free-build");
        bench.build(&build, model, true)?;
        for worlds in [1024, 8192] {
            let dir = out.join(format!("free-{worlds}"));
            fs::create_dir(&dir)?;
            let cubin = if args.launch_bounds {
                launch::select(bench, &build, &dir, model, worlds)?
            } else {
                build.join("model.cubin")
            };
            fs::hard_link(cubin, dir.join("model.cubin"))?;
            paired_trials(bench, &dir, python, "free", model, Some(worlds))?;
            super::microduck_speed::free_scaling(&dir, worlds)?;
        }
        return Ok(());
    }
    for (scene, model, free) in [
        ("free", "MicroDuckSparseEuler", true),
        ("contact", "MuJoCoMicroDuckCollision", false),
    ] {
        let dir = out.join(scene);
        bench.build(&dir, model, free)?;
        paired_trials(bench, &dir, python, scene, model, None)?;
    }
    super::microduck_speed::check(
        super::microduck_speed::Backend::Gpu,
        out,
        args.baseline.as_deref(),
    )
}

pub(crate) fn run(root: &Path, args: MicroduckCudaArgs) -> Result<()> {
    ensure!(
        args.archived_contact.is_none() || args.cuda_arch == "sm_86",
        "archived contact cubin requires sm_86"
    );
    let benchmarks = root.join("examples/benchmarks");
    let mut bench = Benchmark {
        compiler: args.compiler.canonicalize()?,
        msl: args.modelica_standard_library.canonicalize()?,
        full_source_roots: args.full_source_roots,
        library: root.join("modelica"),
        gate: benchmarks.join("microduck_gate"),
        free_fixture: benchmarks.join("microduck_gpu"),
        training: benchmarks.join("microduck_training"),
        cuda_template: root.join("crates/rumoca-phase-codegen/src/templates/cuda-ode"),
        newton: root.join(super::cuda_radix::NEWTON_TEMPLATES),
        nvcc: args.nvcc.clone(),
        arch: args.cuda_arch.clone(),
    };
    if args.implicit_kernel {
        return bench.build_implicit(&args.output);
    }
    if !args.walking_contact.is_empty() {
        return bench.verify_walking_contact(root, &args);
    }
    verify_checksums(&bench.gate.join("fixture"))?;
    verify_checksums(&bench.free_fixture)?;
    if args.compile_only {
        fs::create_dir(&args.output)?;
        for (scene, model) in [
            ("free", "MicroDuckSparseEuler"),
            ("contact", "MuJoCoMicroDuckCollision"),
        ] {
            let dir = args.output.join(scene);
            super::compile_cuda_scene(
                &format!("microduck/{scene}"),
                args.assemble,
                || bench.compile_scene(&dir, model, scene == "free"),
                || bench.compile_cubin(&dir, model, "model.cubin"),
            )?;
        }
        return Ok(());
    }
    if args.compare_warp {
        if args.archived_contact.is_none() || args.archive_trace {
            fs::create_dir(&args.output)?;
        }
        return compare(root, &mut bench, &args);
    }
    bench.build(&args.output, "MicroDuckSparseEuler", true)?;
    bench.replay(&args.output, "MicroDuckSparseEuler", "replay", true, None)?;
    print!("{}", fs::read_to_string(args.output.join("replay.tsv"))?);
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::{MicroduckCudaArgs, native_arch, pinned_target};

    #[test]
    fn comparison_requires_matching_gpu_and_native_target() {
        let card = "NVIDIA GeForce RTX 5090, 600.1, 12.0";
        assert!(pinned_target(card, "sm_120").unwrap());
        assert!(!pinned_target(card, "sm_86").unwrap());
        assert!(pinned_target("NVIDIA GeForce RTX 3090, 595.71.05, 8.6", "sm_86").unwrap());
        assert!(!pinned_target("NVIDIA GeForce RTX 3090 Ti, 595.71.05, 8.6", "sm_86").unwrap());
    }
    use clap::Parser;

    #[test]
    fn launch_bounds_are_opt_in_and_limited_to_free_scaling() {
        #[derive(Parser)]
        struct Cli {
            #[command(flatten)]
            run: MicroduckCudaArgs,
        }
        let args = "test compiler msl out --compare-warp --python python".split_whitespace();
        assert!(Cli::try_parse_from(args.clone().chain(["--launch-bounds"])).is_err());
        let default = Cli::try_parse_from(args.clone().chain(["--free-scaling"])).unwrap();
        assert!(!default.run.launch_bounds);
        let tuned = Cli::try_parse_from(args.chain(["--free-scaling", "--launch-bounds"])).unwrap();
        assert!(tuned.run.launch_bounds);
    }

    #[test]
    fn native_arch_accepts_single_and_double_digit_capability_majors() {
        assert_eq!(
            native_arch("NVIDIA GeForce RTX 3090, 595.71.05, 8.6\n").unwrap(),
            "sm_86"
        );
        assert_eq!(native_arch("NVIDIA device, 600.1, 12.0").unwrap(), "sm_120");
    }

    #[test]
    fn native_arch_rejects_ambiguous_or_malformed_input() {
        for invalid in [
            "8.6",
            "gpu, N/A",
            "gpu, 0.1",
            "gpu, 8.10",
            "gpu, 8.6.1",
            "gpu, 8.6\ngpu, 9.0",
        ] {
            assert!(native_arch(invalid).is_err(), "{invalid}");
        }
    }
}
