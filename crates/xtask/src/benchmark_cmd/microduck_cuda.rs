mod archive;
mod backlash;
mod launch;
mod pollen;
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
    /// Build the velocity derivative while retaining the pinned Pollen factor and solve.
    #[arg(long, conflicts_with_all = ["compare_warp", "implicit_kernel", "walking_contact", "compile_only"])]
    implicit_derivative_kernel: bool,
    /// Build the selected 34-DOF Velocity2 rough stages in OUTPUT (comma-separated).
    #[arg(long, value_enum, value_delimiter = ',', conflicts_with_all = ["walking_input", "compare_warp", "implicit_kernel", "implicit_derivative_kernel"])]
    backlash: Vec<backlash::Stage>,
    /// Per-call CUDA local array budget for the generated convex collision stages.
    /// Omit to use external frame storage. Check device memory before large runs.
    #[arg(long, requires = "backlash", value_parser = clap::value_parser!(u32).range(1..))]
    convex_local_bytes: Option<u32>,
    /// Build the walking physics without a trace or a prescribed-action replay.
    #[arg(long, group = "walking_input", conflicts_with_all = ["compile_only","compare_warp","implicit_kernel","implicit_derivative_kernel"])]
    pollen_physics: bool,
    /// Verify a native walking rollout. Repeat to check multiple traces on one cubin.
    #[arg(long, group = "walking_input", conflicts_with_all = ["compare_warp", "implicit_kernel", "compile_only"])]
    walking_contact: Vec<PathBuf>,
    /// Use the generated Modelica headers from this cuda-binned build.
    #[arg(long, requires = "walking_input")]
    binned: Option<PathBuf>,
    /// Use the walking cubin already built in OUTPUT to check additional traces.
    #[arg(long, requires = "walking_contact")]
    replay_walking: bool,
    /// Compile walking physics and servo with the full Rumoca and MSL trees.
    #[arg(long, requires = "walking_contact")]
    full_source_roots: bool,
    /// Compile the Modelica BAM controller in a fresh directory and drive the walking graph with it.
    #[arg(long, requires = "walking_input", group = "walking_servo")]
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
    /// Emit CUDA sources for the selected --backlash stages or the free and contact scenes.
    #[arg(long, conflicts_with_all = ["compare_warp", "implicit_kernel"])]
    compile_only: bool,
    /// Include NVCC assembly when measuring --compile-only. Omit --build-cache for a cold run.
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
    pollen_physics: bool,
    convex_local_bytes: Option<u32>,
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
    ImplicitDerivative,
    Walking,
    Newton,
    Servo,
    SelfContact,
    Sensors,
    Backlash(backlash::Stage),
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

pub(super) fn backlash_modules() -> impl Iterator<Item = PathBuf> {
    use clap::ValueEnum;
    backlash::Stage::value_variants().iter().map(|stage| {
        let name = stage.names().0;
        Path::new(name).join(format!("{name}.cubin"))
    })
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
            CudaTarget::Backlash(stage) => stage.template(),
            CudaTarget::ImplicitDerivative => (
                "implicit_derivative.cu.jinja",
                "implicit_derivative_owners.cuh.jinja",
            ),
            CudaTarget::Sensors => (
                "walking_sensors.cu.jinja",
                "walking_sensors_owners.cuh.jinja",
            ),
            CudaTarget::SelfContact => ("walking_self.cu.jinja", "walking_self_owners.cuh.jinja"),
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
        if matches!(
            variant,
            CudaTarget::Walking
                | CudaTarget::Newton
                | CudaTarget::Sensors
                | CudaTarget::Backlash(_)
        ) {
            parts.push(self.training.join("walking_apply.cuh.jinja"));
        }
        if matches!(
            variant,
            CudaTarget::Backlash(backlash::Stage::BoxMesh | backlash::Stage::Heightfield)
        ) {
            parts.push(self.training.join("backlash_frames.cuh.jinja"));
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
            CudaTarget::Walking
            | CudaTarget::Newton
            | CudaTarget::SelfContact
            | CudaTarget::Backlash(_)
            | CudaTarget::Sensors
            | CudaTarget::Servo
            | CudaTarget::ImplicitDerivative => {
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
        if let Some(bytes) = self.convex_local_bytes
            && matches!(
                variant,
                CudaTarget::Backlash(backlash::Stage::BoxMesh | backlash::Stage::Heightfield)
            )
        {
            manifest.insert("cuda_local_arrays".into(), Value::Boolean(true));
            manifest["specialization"]["local_budget_bytes"] = Value::Integer(i64::from(bytes));
        }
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
            "MicroDuckWalkingContact"
                | "MicroDuckWalkingNewton"
                | "PollenWalkingNewton"
                | "MicroDuckWalkingServo"
                | "PollenReward"
        ) || backlash::Stage::for_model(model).is_some()
        {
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
        let entry = if let Some(stage) = backlash::Stage::for_model(model) {
            stage.local_entry(src, dir)?
        } else {
            super::cuda_radix::resident_sources::local_entry(
                src,
                dir,
                roots.first().map(PathBuf::as_path),
            )?
        };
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
        if matches!(
            model,
            "MicroDuckWalkingContact"
                | "MicroDuckWalkingNewton"
                | "PollenWalkingNewton"
                | "MicroDuckSelfContact"
                | "PollenReward"
        ) || backlash::Stage::for_model(model).is_some()
        {
            if self.pollen_physics {
                nvcc.arg("-DRMC_POLLEN_381");
            }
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

    fn build_implicit(&self, dir: &Path, derivative: bool) -> Result<()> {
        let (variant, model, artifact) = if derivative {
            (
                CudaTarget::ImplicitDerivative,
                "PollenImplicitDerivative",
                "implicit-derivative.cubin",
            )
        } else {
            (
                CudaTarget::Implicit,
                "PollenImplicitSolve",
                "pollen-implicit.cubin",
            )
        };
        fs::create_dir(dir)?;
        self.stage_target(&dir.join("target"), variant)?;
        self.compile(dir, model, &self.training.join(format!("{model}.mo")))?;
        self.compile_cubin(dir, model, artifact)?;
        println!("{}", dir.join(artifact).display());
        Ok(())
    }

    fn build_sensors(&self, args: &MicroduckCudaArgs) -> Result<()> {
        let dir = args.output.join("sensors");
        fs::create_dir(&dir)?;
        let model = "PollenReward";
        self.stage_target(&dir.join("target"), CudaTarget::Sensors)?;
        super::compile_cuda_scene(
            "microduck/walking-sensors",
            true,
            || self.compile(&dir, model, &self.training.join(format!("{model}.mo"))),
            || self.compile_cubin(&dir, model, "walking-sensors.cubin"),
        )
    }

    fn build_newton(&self, root: &Path, args: &MicroduckCudaArgs) -> Result<()> {
        let solver = args.output.join("newton");
        fs::create_dir(&solver)?;
        let model = if args.pollen_physics {
            "PollenWalkingNewton"
        } else {
            "MicroDuckWalkingNewton"
        };
        self.stage_target(&solver.join("target"), CudaTarget::Newton)?;
        super::compile_cuda_scene(
            "microduck/walking-newton",
            true,
            || {
                self.compile(
                    &solver,
                    model,
                    &self.training.join("MicroDuckWalkingNewton.mo"),
                )?;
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
            if args.pollen_physics {
                jobs.push(builds.submit(|| self.build_sensors(args)));
                jobs.push(builds.submit(|| pollen::build_self_contact(self, root, args)));
            }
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
        pollen_physics: args.pollen_physics,
        convex_local_bytes: args.convex_local_bytes,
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
    if !args.backlash.is_empty() {
        return backlash::build(&bench, &args);
    }
    if args.implicit_kernel || args.implicit_derivative_kernel {
        return bench.build_implicit(&args.output, args.implicit_derivative_kernel);
    }
    if args.pollen_physics || !args.walking_contact.is_empty() {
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

    #[derive(Parser)]
    struct Cli {
        #[command(flatten)]
        run: MicroduckCudaArgs,
    }

    #[test]
    fn launch_bounds_are_opt_in_and_limited_to_free_scaling() {
        let args = "test compiler msl out --compare-warp --python python".split_whitespace();
        assert!(Cli::try_parse_from(args.clone().chain(["--launch-bounds"])).is_err());
        let default = Cli::try_parse_from(args.clone().chain(["--free-scaling"])).unwrap();
        assert!(!default.run.launch_bounds);
        let tuned = Cli::try_parse_from(args.chain(["--free-scaling", "--launch-bounds"])).unwrap();
        assert!(tuned.run.launch_bounds);
    }

    #[test]
    fn convex_storage_requires_a_backlash_build_and_a_positive_budget() {
        let args = "test compiler msl out".split_whitespace();
        let budget = ["--convex-local-bytes", "98304"];
        assert!(Cli::try_parse_from(args.clone().chain(budget)).is_err());
        let stages = args.chain(["--backlash", "heightfield,box-mesh"]);
        let tuned = Cli::try_parse_from(stages.clone().chain(budget)).unwrap();
        assert_eq!(tuned.run.convex_local_bytes, Some(98304));
        assert!(Cli::try_parse_from(stages.chain(["--convex-local-bytes", "0"])).is_err());
    }

    #[test]
    fn backlash_builds_binaries_unless_only_sources_are_requested() {
        let stages = "test compiler msl out --backlash heightfield,box-mesh".split_whitespace();
        let build = Cli::try_parse_from(stages.clone()).unwrap();
        assert!(build.run.build_cubins());
        assert!(Cli::try_parse_from(stages.clone().chain(["--assemble"])).is_err());
        let sources = stages.chain(["--compile-only"]);
        assert!(
            !Cli::try_parse_from(sources.clone())
                .unwrap()
                .run
                .build_cubins()
        );
        let assembled = Cli::try_parse_from(sources.chain(["--assemble"])).unwrap();
        assert!(assembled.run.build_cubins());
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
