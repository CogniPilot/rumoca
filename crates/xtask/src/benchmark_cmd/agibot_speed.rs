//! Compile the benchmark with the current targets and compare interleaved runs.

use anyhow::{Context, Result, bail, ensure};
use clap::{Args as ClapArgs, ValueEnum};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::{
    collections::BTreeMap,
    fs::{self, File},
    path::{Path, PathBuf},
    process::Command,
    time::Instant,
};
use toml::{Table, Value};

const PAIRS: usize = 5;
const SAMPLES: usize = 10;
const STEPS: usize = 24;
const BRANCH_COUNT: u32 = 13;
const BRANCH_WIDTH: u32 = 16;
const BRANCH_WORKER_BYTES: u32 = 65_536;

#[derive(Clone, Copy, Debug, PartialEq, Eq, ValueEnum)]
enum Backend {
    Cpu,
    Gpu,
    Both,
}

impl Backend {
    fn cases(self) -> &'static [&'static str] {
        match self {
            Self::Cpu => &["cpu"],
            Self::Gpu => &["gpu"],
            Self::Both => &["cpu", "gpu"],
        }
    }
}

#[derive(ClapArgs, Clone, Debug, PartialEq, Eq)]
pub(crate) struct Args {
    compiler: PathBuf,
    msl: PathBuf,
    assets: PathBuf,
    output: PathBuf,
    /// Interpreter used only for the pinned MuJoCo reference.
    #[arg(long, required_unless_present = "compile_only")]
    python: Option<PathBuf>,
    /// Emit the two CUDA sources and ABI headers without running the replay.
    #[arg(long, conflicts_with = "baseline")]
    compile_only: bool,
    /// Also time compilation through the GPU binaries with a fresh cache per scene.
    #[arg(long, requires = "compile_only")]
    assemble: bool,
    #[arg(long, value_enum, default_value = "both")]
    backend: Backend,
    /// Previous gate.json from the same runner, for a second regression check.
    #[arg(long)]
    baseline: Option<PathBuf>,
    /// Enforce the previous speed while working toward MuJoCo parity.
    #[arg(long, requires = "baseline")]
    regression_only: bool,
    #[arg(long, default_value = "sm_86")]
    cuda_arch: String,
    /// Measure the cooperative entry in place of the current production launch.
    #[arg(long)]
    cooperative_gpu: bool,
    /// Shared scratch budget for cooperative pointwise Maps in that launch.
    #[arg(long, requires = "cooperative_gpu")]
    warp_map_scratch_bytes: Option<u32>,
    /// Evaluate the pinned rig's kinematics with root-to-leaf quaternion branches.
    #[arg(long, requires = "warp_map_scratch_bytes")]
    branch_kinematics: bool,
    /// Launch the checked exact refresh runs in order over resident state.
    #[arg(long, conflicts_with = "cooperative_gpu")]
    staged_gpu: bool,
    /// Pin all subprocesses to one logical CPU.
    #[arg(long)]
    core: Option<usize>,
}

#[derive(Deserialize)]
struct Timing {
    steps: usize,
    samples_us: Vec<f64>,
}

impl Timing {
    fn median(&self) -> Result<f64> {
        ensure!(
            self.steps == STEPS && self.samples_us.len() == SAMPLES,
            "expected {SAMPLES} samples of {STEPS} steps"
        );
        ensure!(
            self.samples_us.iter().all(|x| x.is_finite() && *x > 0.),
            "invalid timing sample"
        );
        median(self.samples_us.clone())
    }
}

#[derive(Serialize, Deserialize)]
struct Gate {
    protocol: String,
    ratios: BTreeMap<String, f64>,
    #[serde(default)]
    medians_us: BTreeMap<String, EngineTimes>,
    failures: Vec<String>,
}

#[derive(Serialize, Deserialize)]
struct EngineTimes {
    rumoca: f64,
    reference: f64,
}

fn median(mut samples: Vec<f64>) -> Result<f64> {
    ensure!(!samples.is_empty(), "missing timing samples");
    samples.sort_by(f64::total_cmp);
    let index = samples.len() / 2;
    Ok((samples[index] + samples[(samples.len() - 1) / 2]) * 0.5)
}

fn verify_assets(pins: &str, assets: &Path, include_modelica: bool) -> Result<()> {
    let mut has_mjcf = false;
    for line in pins.lines() {
        let (expected, relative) = line.split_once("  ").context("invalid SHA256SUMS row")?;
        if !include_modelica
            && matches!(
                relative,
                "AgibotA3UltraP1.mo" | "Sonic089CollisionGeometry.mo"
            )
        {
            continue;
        }
        has_mjcf |= relative == "a3_089_rigid_foot_loop.xml";
        let path = assets.join(relative);
        let mut digest = Sha256::new();
        std::io::copy(
            &mut File::open(&path).with_context(|| format!("{}", path.display()))?,
            &mut digest,
        )?;
        ensure!(
            format!("{:x}", digest.finalize()) == expected,
            "fixture checksum changed for {}",
            path.display()
        );
    }
    ensure!(has_mjcf, "missing AgiBot MJCF pin");
    Ok(())
}

pub(super) fn verify_mjlab_assets(fixture: &Path, assets: &Path) -> Result<()> {
    let pins = fs::read_to_string(fixture.join("SHA256SUMS"))?;
    verify_assets(&pins, assets, false)
}

fn fixture_protocol(fixture: &Path, assets: &Path) -> Result<String> {
    let pins = fs::read_to_string(fixture.join("SHA256SUMS"))?;
    verify_assets(&pins, assets, true)?;
    Ok(format!(
        "a3-089-5ms-24-steps-1-world-v1:{:x}",
        Sha256::digest(pins)
    ))
}

fn logged(command: &mut Command, path: &Path) -> Result<()> {
    let file = File::create(path)?;
    let status = command
        .stdout(file.try_clone()?)
        .stderr(file)
        .status()
        .with_context(|| format!("start {command:?}"))?;
    ensure!(
        status.success(),
        "{command:?} failed, see {}",
        path.display()
    );
    Ok(())
}

fn timing(command: &mut Command, path: &Path) -> Result<f64> {
    logged(command, path)?;
    let log = fs::read_to_string(path)?;
    let summary = log.lines().last().context("missing timing summary")?;
    serde_json::from_str::<Timing>(summary)
        .with_context(|| format!("invalid timing summary in {}", path.display()))?
        .median()
}

struct Benchmark<'a> {
    root: &'a Path,
    args: &'a Args,
    fixture: PathBuf,
    assets: PathBuf,
    target: PathBuf,
    output: PathBuf,
    core: usize,
}

impl Benchmark<'_> {
    fn command(&self, program: impl AsRef<std::ffi::OsStr>) -> Command {
        let mut command = Command::new("taskset");
        command.args(["-c", &self.core.to_string()]).arg(program);
        command.envs([
            ("OMP_NUM_THREADS", "1"),
            ("OPENBLAS_NUM_THREADS", "1"),
            ("RAYON_NUM_THREADS", "1"),
            ("CUDA_VISIBLE_DEVICES", "0"),
        ]);
        let driver = Path::new("/run/opengl-driver/lib");
        if driver.join("libcuda.so.1").is_file() {
            let previous = std::env::var_os("LD_LIBRARY_PATH").unwrap_or_default();
            if let Ok(paths) = std::env::join_paths(
                std::iter::once(driver.to_path_buf()).chain(std::env::split_paths(&previous)),
            ) {
                command.env("LD_LIBRARY_PATH", paths);
            }
        }
        command
    }

    fn stage_target(&self) -> Result<()> {
        fs::create_dir(&self.target)?;
        let built_in = self
            .root
            .join("crates/rumoca-phase-codegen/src/templates/cuda-ode/target.toml");
        let mut manifest: Table = fs::read_to_string(built_in)?.parse()?;
        manifest.remove("partials");
        manifest.insert("cuda_packed_calls".into(), Value::Boolean(true));
        if let Some(bytes) = self.args.warp_map_scratch_bytes {
            let min_points = if self.args.branch_kinematics {
                BRANCH_COUNT
            } else {
                32
            };
            let mut maps = Table::from_iter([
                ("min_points".into(), Value::Integer(min_points.into())),
                ("warp_scratch_bytes".into(), Value::Integer(bytes.into())),
            ]);
            if self.args.branch_kinematics {
                maps.insert(
                    "warp_local_bytes".into(),
                    Value::Integer(BRANCH_WORKER_BYTES.into()),
                );
            }
            manifest.insert("cuda_maps".into(), Value::Table(maps));
        }
        let files = manifest["files"]
            .as_array_mut()
            .context("CUDA target files")?;
        let first = files[0].as_table_mut().context("CUDA source entry")?;
        first.remove("shared_as");
        let source_template = if self.args.staged_gpu {
            "model-staged.cu.jinja"
        } else {
            "model.cu.jinja"
        };
        first.insert("template".into(), Value::String(source_template.into()));
        files.push(Value::Table(Table::from_iter([
            ("path".into(), Value::String("layout.h".into())),
            (
                "template".into(),
                Value::String("gpu_layout.h.jinja".into()),
            ),
        ])));
        manifest.extend(fs::read_to_string(self.fixture.join("profile.toml"))?.parse::<Table>()?);
        fs::write(self.target.join("target.toml"), toml::to_string(&manifest)?)?;
        for file in [source_template, "gpu_layout.h.jinja"] {
            fs::copy(self.fixture.join(file), self.target.join(file))?;
        }
        Ok(())
    }

    fn stage_assets(&self) -> Result<()> {
        fs::create_dir(&self.assets)?;
        let name = "AgibotA3UltraP1.mo";
        let model = fs::read_to_string(self.args.assets.join(name))?;
        let model = model.replace(
            "Rumoca.Systems.Humanoid.AgibotA3Ultra.Geometry",
            "RumPakStd.Entities.AgibotA3Ultra.Geometry",
        );
        fs::write(self.assets.join(name), model)?;
        let contacts = "Sonic089CollisionGeometry.mo";
        fs::copy(self.args.assets.join(contacts), self.assets.join(contacts))?;
        Ok(())
    }

    fn compile_scene(&self, scene: &str, directory: &Path) -> Result<()> {
        fs::create_dir(directory)?;
        let source = directory.join("AgibotVelocityTraining.mo");
        let kinematics = if self.args.branch_kinematics {
            format!(
                "    useBranchKinematics=true,\n    kinematicBranchCount={BRANCH_COUNT},\n    kinematicBranchWidth={BRANCH_WIDTH},\n"
            )
        } else {
            String::new()
        };
        fs::write(
            &source,
            format!(
                "model AgibotVelocityTraining\n  extends RumPakStd.Entities.AgibotA3Ultra.VelocityTrainingPlant(\n    enableGeometryContact={},\n{kinematics}    rig=AgibotA3UltraP1.Data(selfColliders=Sonic089CollisionGeometry()));\nend AgibotVelocityTraining;\n",
                scene == "collision",
            ),
        )?;
        let cache_root = if self.args.assemble {
            directory
        } else {
            &self.output
        };
        let mut compile = Command::new(&self.args.compiler);
        compile
            .arg("--cache-dir")
            .arg(cache_root.join("cache"))
            .arg("compile")
            .arg(&source)
            .args(["--model", "AgibotVelocityTraining"]);
        for root in [
            self.root.join("modelica/Rumoca"),
            self.root.join("modelica/packs/RumPakStd"),
            self.assets.clone(),
            self.args.msl.clone(),
        ] {
            compile.arg("--source-root").arg(root);
        }
        compile
            .arg("--target")
            .arg(&self.target)
            .arg("-o")
            .arg(directory);
        let start = Instant::now();
        logged(&mut compile, &directory.join("export.log"))?;
        println!(
            "agibot/{scene} compile {:.3} s",
            start.elapsed().as_secs_f64()
        );
        Ok(())
    }

    fn compile_scenes(&self) -> Result<()> {
        for scene in ["free", "collision"] {
            let dir = self.output.join(scene);
            super::compile_cuda_scene(
                &format!("agibot/{scene}"),
                self.args.assemble,
                || self.compile_scene(scene, &dir),
                || self.build_device(&dir),
            )?;
        }
        Ok(())
    }

    fn build_scene(&self, scene: &str, directory: &Path) -> Result<()> {
        self.compile_scene(scene, directory)?;
        let cxx = std::env::var_os("CXX").unwrap_or_else(|| "c++".into());
        let mut host = self.command(&cxx);
        host.args([
            "-shared",
            "-fPIC",
            "-std=c++17",
            "-O3",
            "-ffp-contract=off",
            "-I",
        ])
        .arg(directory)
        .arg(self.fixture.join("host.cpp"))
        .arg("-o")
        .arg(directory.join("host.so"));
        logged(&mut host, &directory.join("host-build.log"))?;
        Ok(())
    }

    fn build_replay(&self, backend: &str, directory: &Path, cxx: &std::ffi::OsStr) -> Result<()> {
        if backend == "gpu" {
            self.build_device(directory)?;
        }
        let mut replay = if backend == "gpu" {
            self.command("nvcc")
        } else {
            self.command(cxx)
        };
        replay.args(["-std=c++17", "-O2", "-I"]).arg(directory);
        if backend == "gpu" {
            replay.arg("--gpu-architecture").arg(&self.args.cuda_arch);
            replay.args(["-DAGIBOT_CUDA", "--cudadevrt=none", "--cudart=none"]);
            if Path::new("/run/opengl-driver/lib/libcuda.so").is_file() {
                replay.args(["-L", "/run/opengl-driver/lib"]);
            }
            replay.arg("-lcuda");
        }
        replay
            .arg(self.fixture.join("replay.cpp"))
            .arg("-ldl")
            .arg("-o")
            .arg(directory.join(format!("replay-{backend}")));
        logged(
            &mut replay,
            &directory.join(format!("replay-{backend}-build.log")),
        )
    }

    fn build_device(&self, directory: &Path) -> Result<()> {
        let architecture = self
            .args
            .cuda_arch
            .strip_prefix("sm_")
            .context("expected an sm_ CUDA architecture")?;
        let ptx = directory.join("device.ptx");
        logged(
            self.command("nvcc")
                .args(["--ptx", "--gpu-architecture"])
                .arg(format!("compute_{architecture}"))
                .args(["--fmad=false", "-O3", "-DRUMOCA_OMIT_INITIALIZATION"])
                .arg(directory.join("AgibotVelocityTraining_ode.cu"))
                .arg("-o")
                .arg(&ptx),
            &directory.join("device-build.log"),
        )?;
        let refresh = if self.args.cooperative_gpu {
            "refresh_warp_batch"
        } else {
            "refresh_batch"
        };
        let mut entries = vec![
            "AgibotVelocityTraining_typed_workspace_attach".into(),
            format!("AgibotVelocityTraining_{refresh}"),
        ];
        if self.args.warp_map_scratch_bytes.is_some() {
            entries.push("AgibotVelocityTraining_refresh_batch".into());
        }
        if self.args.staged_gpu {
            let runs = exact_refresh_runs(directory)?;
            entries
                .extend((0..runs).map(|run| format!("AgibotVelocityTraining_refresh_stage_{run}")));
        }
        logged(
            self.command("ptxas")
                .args(["-O3", "--fmad=false", "-v", "--gpu-name"])
                .arg(&self.args.cuda_arch)
                .arg("--entry")
                .arg(entries.join(","))
                .arg(ptx)
                .arg("-o")
                .arg(directory.join("device.cubin")),
            &directory.join("device-assembly.log"),
        )
    }

    fn compare(&self, scene: &str, backend: &str, directory: &Path) -> Result<(f64, EngineTimes)> {
        let mut ratios = Vec::new();
        let mut rumoca_times = Vec::new();
        let mut reference_times = Vec::new();
        for attempt in 0..PAIRS {
            let mut rumoca = self.command(directory.join(format!("replay-{backend}")));
            rumoca.arg(directory.join("host.so"));
            if backend == "gpu" {
                let launch = match (self.args.staged_gpu, self.args.cooperative_gpu) {
                    (true, _) => Some("--staged"),
                    (false, false) => Some("--serial"),
                    _ => None,
                };
                rumoca.arg(directory.join("device.cubin")).args(launch);
            }
            let mut reference = self.command(
                self.args
                    .python
                    .as_deref()
                    .context("MuJoCo reference interpreter required")?,
            );
            reference
                .arg(self.fixture.join("reference.py"))
                .arg(self.args.assets.join("a3_089_rigid_foot_loop.xml"))
                .args([scene, backend]);
            let candidate_log = directory.join(format!("{backend}-rumoca-{attempt}.log"));
            let reference_log = directory.join(format!("{backend}-reference-{attempt}.log"));
            let (candidate, oracle) = if attempt % 2 == 0 {
                (
                    timing(&mut rumoca, &candidate_log)?,
                    timing(&mut reference, &reference_log)?,
                )
            } else {
                let oracle = timing(&mut reference, &reference_log)?;
                (timing(&mut rumoca, &candidate_log)?, oracle)
            };
            ratios.push(candidate / oracle);
            rumoca_times.push(candidate);
            reference_times.push(oracle);
        }
        Ok((
            median(ratios)?,
            EngineTimes {
                rumoca: median(rumoca_times)?,
                reference: median(reference_times)?,
            },
        ))
    }
}

fn exact_refresh_runs(directory: &Path) -> Result<u32> {
    let header = fs::read_to_string(directory.join("layout.h"))?;
    header
        .lines()
        .find_map(|line| line.strip_prefix("constexpr unsigned refresh_stage_count = "))
        .and_then(|count| count.strip_suffix(';'))
        .and_then(|count| count.parse::<u32>().ok())
        .filter(|&runs| runs != 0)
        .context("the generated target has no supported exact refresh run count")
}

fn check_ratio(name: &str, ratio: f64, baseline: Option<&Gate>, require_win: bool) -> Result<()> {
    ensure!(ratio.is_finite() && ratio > 0., "{name}: invalid ratio");
    if let Some(previous) = baseline {
        let previous = previous
            .ratios
            .get(name)
            .context("case missing from baseline")?;
        ensure!(
            ratio <= *previous,
            "{name}: ratio {ratio:.4} regressed from {previous:.4}"
        );
    }
    ensure!(
        !require_win || ratio < 1.,
        "{name}: Rumoca is {ratio:.4}× MuJoCo step time"
    );
    Ok(())
}

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    let fixture = root.join("examples/benchmarks/agibot_speed");
    let mode = if args.staged_gpu {
        "staged".to_owned()
    } else if let Some(bytes) = args.warp_map_scratch_bytes {
        let kinematics = if args.branch_kinematics {
            "-branches"
        } else {
            ""
        };
        format!("cooperative-map-{bytes}{kinematics}")
    } else if args.cooperative_gpu {
        "cooperative".to_owned()
    } else {
        "serial".to_owned()
    };
    let protocol = format!(
        "{}:{}:{}",
        fixture_protocol(&fixture, &args.assets)?,
        args.cuda_arch,
        mode,
    );
    let baseline = args
        .baseline
        .as_ref()
        .map(fs::read)
        .transpose()?
        .map(|data| serde_json::from_slice::<Gate>(&data))
        .transpose()?;
    if let Some(previous) = &baseline {
        ensure!(
            previous.protocol == protocol,
            "baseline uses a different fixture"
        );
    }
    fs::create_dir(&args.output).context("benchmark output must be a new directory")?;
    let output = args.output.canonicalize()?;
    let benchmark = Benchmark {
        root,
        args,
        fixture,
        assets: output.join("modelica"),
        target: output.join("target"),
        output,
        core: match args.core {
            Some(core) => core,
            None => super::first_allowed_core()?,
        },
    };
    benchmark.stage_assets()?;
    benchmark.stage_target()?;
    if args.compile_only {
        return benchmark.compile_scenes();
    }
    let mut gate = Gate {
        protocol,
        ratios: BTreeMap::new(),
        medians_us: BTreeMap::new(),
        failures: Vec::new(),
    };
    let cxx = std::env::var_os("CXX").unwrap_or_else(|| "c++".into());
    for scene in ["free", "collision"] {
        let directory = benchmark.output.join(scene);
        if let Err(error) = benchmark.build_scene(scene, &directory) {
            gate.failures.push(format!("{scene}: {error:#}"));
            continue;
        }
        for backend in args.backend.cases() {
            let name = format!("{backend}/{scene}");
            let comparison = benchmark
                .build_replay(backend, &directory, &cxx)
                .and_then(|()| benchmark.compare(scene, backend, &directory));
            match comparison {
                Ok((ratio, times)) => {
                    gate.failures.extend(
                        check_ratio(&name, ratio, baseline.as_ref(), !args.regression_only)
                            .err()
                            .map(|error| error.to_string()),
                    );
                    gate.medians_us.insert(name.clone(), times);
                    gate.ratios.insert(name, ratio);
                }
                Err(error) => gate.failures.push(format!("{name}: {error:#}")),
            }
        }
    }
    let report = serde_json::to_string_pretty(&gate)?;
    println!("{report}");
    fs::write(benchmark.output.join("gate.json"), report + "\n")?;
    if !gate.failures.is_empty() {
        bail!("AgiBot step comparison failed; see gate.json and the associated logs");
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn mjlab_requires_the_pinned_mjcf_and_meshes_only() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let path = dir.path();
        let mut pins = String::new();
        for name in [
            "a3_089_rigid_foot_loop.xml",
            "mesh.STL",
            "AgibotA3UltraP1.mo",
        ] {
            pins.push_str(&format!("{:x}  {name}\n", Sha256::digest(name)));
            if !name.ends_with(".mo") {
                fs::write(path.join(name), name)?;
            }
        }
        fs::write(path.join("SHA256SUMS"), pins)?;
        verify_mjlab_assets(path, path)?;
        assert!(fixture_protocol(path, path).is_err());
        fs::write(path.join("mesh.STL"), "changed")?;
        assert!(verify_mjlab_assets(path, path).is_err());
        assert!(verify_assets("", path, false).is_err());
        Ok(())
    }

    #[test]
    fn speed_gate_rejects_losses_and_regressions_separately() {
        let name = "gpu/collision";
        let baseline = Gate {
            protocol: "test".into(),
            ratios: BTreeMap::from([(name.into(), 0.5)]),
            medians_us: BTreeMap::new(),
            failures: Vec::new(),
        };
        assert!(check_ratio(name, 0.49, Some(&baseline), true).is_ok());
        assert!(
            check_ratio(name, 0.51, Some(&baseline), true)
                .unwrap_err()
                .to_string()
                .contains("regressed")
        );
        assert!(check_ratio(name, 1., None, true).is_err());
        assert!(check_ratio(name, f64::NAN, None, true).is_err());
        assert!(check_ratio("cpu/free", 0.1, Some(&baseline), false).is_err());
        let slower_baseline = Gate {
            ratios: BTreeMap::from([(name.into(), 5.)]),
            ..baseline
        };
        assert!(check_ratio(name, 4., Some(&slower_baseline), false).is_ok());
        assert!(check_ratio(name, 4., Some(&slower_baseline), true).is_err());
    }

    #[test]
    fn timing_requires_a_complete_finite_run() {
        let mut timing = Timing {
            steps: STEPS,
            samples_us: vec![42.; SAMPLES],
        };
        assert_eq!(timing.median().unwrap(), 42.);
        timing.samples_us[1] = f64::NAN;
        assert!(timing.median().is_err());
        timing.samples_us.pop();
        assert!(timing.median().is_err());
    }
}
