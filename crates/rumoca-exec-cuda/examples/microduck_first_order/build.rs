// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use std::{
    env, fs,
    path::{Path, PathBuf},
    process::Command,
    time::Instant,
};

use clap::Args;
use toml::{Table, Value};

use crate::Result;

#[derive(Args)]
pub(crate) struct Build {
    #[arg(long)]
    compiler: PathBuf,
    #[arg(long)]
    out: PathBuf,
    /// Also compile a native CUDA image, using this exact compute capability.
    #[arg(long)]
    arch: Option<String>,
    #[arg(long, default_value = "nvcc")]
    nvcc: PathBuf,
    /// Compile just the PPO actor, critic and optimizer for a walking deployment.
    #[arg(long, requires = "arch")]
    ppo: bool,
}

const OPTIONS: &str = r#"
call_precision = "f32"
cuda_packed_calls = true
[[files]]
path = "robot.cuh"
template = "robot.cuh.jinja"
[differentiation]
mode = "auto"
paired_tangents = true
[specialization]
schema_version = 2
name = "scatter-device"
layout = "dense-host-v1"
device_arithmetic = "nvptx-f32"
integer_deployment = "wide"
admits_nested_map_frames = false
max_call_partition_operations = 256
local_budget_bytes = 4096
max_unrolled_operations = 1024
max_unrolled_passes = 32
"#;

fn target(root: &Path, source: &Path, out: &Path, plant: bool) -> Result<()> {
    let builtin = root.join("crates/rumoca-phase-codegen/src/templates/cuda-ode");
    let mut manifest = fs::read_to_string(builtin.join("target.toml"))?.parse::<Table>()?;
    manifest.remove("partials");
    manifest.extend(OPTIONS.parse::<Table>()?);
    if plant {
        // Expand the medium, fixed-size transfers at the observation and
        // integration boundaries. Larger arrays use the counted device loop.
        manifest.extend("[cuda_maps]\nmin_points = 0\ninline_copy_bytes = 256".parse::<Table>()?);
    }
    manifest["capabilities"]["tensor"]["dtypes"] =
        Value::Array(vec![Value::from("f64"), Value::from("f32")]);
    fs::create_dir_all(out)?;
    fs::write(out.join("target.toml"), toml::to_string(&manifest)?)?;
    let shared = root.join("crates/rumoca-exec-cuda/templates/newton");
    let mut header = fs::read_to_string(source.join("operators.cuh.jinja"))?;
    for file in [
        "resident_operators.cuh.jinja",
        "resident_owner_bindings.cuh.jinja",
    ] {
        header.push_str(&fs::read_to_string(shared.join(file))?);
    }
    if plant {
        header.push_str(&fs::read_to_string(source.join("geometry.cuh.jinja"))?);
    }
    fs::write(out.join("robot.cuh.jinja"), header)?;
    Ok(())
}

// Stage just the transitive source closure. Avoid benchmarking a full library scan.
const PLANT: &[&str] = &[
    "package",
    "Actuators/package",
    "Actuators/BamServos",
    "ReinforcementLearning/package",
    "ReinforcementLearning/VelocityTracking",
    "ReinforcementLearning/ActorFit",
    "ReinforcementLearning/DiscountedWindow",
    "ReinforcementLearning/ValueFit",
    "ReinforcementLearning/PolicyWindow",
    "ReinforcementLearning/Adam",
    "LieGroups/package",
    "LieGroups/SO3/package",
    "LieGroups/SO3/Quat/package",
    "LieGroups/SO3/Quat/to_DCM",
    "MathUtilities/package",
    "MathUtilities/fusedMultiplyAdd",
    "LinearAlgebra/package",
    "LinearAlgebra/SymmetricMatrix/package",
    "LinearAlgebra/FusedProducts",
    "LinearAlgebra/ColumnCholesky",
    "MultiBodyLie/package",
    "MultiBodyLie/HingeSteps",
    "MultiBodyLie/HingeSensitivity",
    "MultiBodyLie/RootFrame",
    "MultiBodyLie/FusedKinematics",
    "MultiBodyLie/PyramidSteps",
    "MultiBodyLie/PyramidBlocks",
];
const PPO: &[&str] = &[
    "package",
    "NeuralNetworks/package",
    "NeuralNetworks/dense",
    "ReinforcementLearning/package",
    "ReinforcementLearning/Random",
    "ReinforcementLearning/Adam",
    "ReinforcementLearning/PPO",
];

fn sources(root: &Path, out: &Path, names: &[&str]) -> Result<()> {
    let library = root.join("modelica/Rumoca");
    for name in names {
        let relative = format!("{name}.mo");
        let dest = out.join(&relative);
        fs::create_dir_all(dest.parent().ok_or("invalid source path")?)?;
        fs::copy(library.join(relative), dest)?;
    }
    Ok(())
}

#[derive(serde::Serialize)]
struct Compilation {
    program: String,
    version: String,
    arguments: Vec<String>,
    elapsed_s: f64,
}

fn run(cmd: &mut Command) -> Result<Compilation> {
    let version = Command::new(cmd.get_program()).arg("--version").output()?;
    if !version.status.success() {
        return Err(format!("cannot identify compiler {:?}", cmd.get_program()).into());
    }
    let start = Instant::now();
    let status = cmd.status()?;
    if !status.success() {
        return Err(format!("{cmd:?} failed with {status}").into());
    }
    Ok(Compilation {
        elapsed_s: start.elapsed().as_secs_f64(),
        program: cmd.get_program().to_string_lossy().into_owned(),
        arguments: cmd
            .get_args()
            .map(|v| v.to_string_lossy().into_owned())
            .collect(),
        version: String::from_utf8(version.stdout)?.trim().to_owned(),
    })
}

impl Build {
    pub(crate) fn build(&self) -> Result<()> {
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let (dir, model, binary, closure) = if self.ppo {
            ("ppo", "LabPPO", "ppo", PPO)
        } else {
            ("first_order", "BamWalker", "walk", PLANT)
        };
        let source = root
            .join("examples/benchmarks/microduck_training")
            .join(dir);
        let started = Instant::now();
        if ["generated", "cache", "walk.so", "walk.cubin", "ppo.cubin"]
            .iter()
            .any(|path| self.out.join(path).exists())
        {
            return Err("use a fresh --out directory for a cold build".into());
        }
        let templates = self.out.join("target");
        let library = self.out.join("Rumoca");
        target(&root, &source, &templates, !self.ppo)?;
        sources(&root, &library, closure)?;
        let setup_s = started.elapsed().as_secs_f64();
        let rumoca = run(Command::new(&self.compiler)
            .arg("--cache-dir")
            .arg(self.out.join("cache"))
            .arg("compile")
            .arg(source.join(format!("{model}.mo")))
            .args(["--model", model, "--source-root"])
            .arg(library)
            .arg("--target")
            .arg(templates)
            .arg("-o")
            .arg(self.out.join("generated")))?;
        let input = source.join(format!("{binary}.cu"));
        let host = if self.ppo {
            None
        } else {
            Some(run(Command::new(
                env::var_os("CXX").unwrap_or_else(|| "c++".into()),
            )
            .args([
                "-std=c++17",
                "-O2",
                "-fPIC",
                "-shared",
                "-ffp-contract=off",
                "-x",
                "c++",
                "-I",
            ])
            .arg(&self.out)
            .arg(&input)
            .arg("-o")
            .arg(self.out.join("walk.so")))?)
        };
        let cuda = if let Some(arch) = &self.arch {
            if !arch
                .strip_prefix("sm_")
                .is_some_and(|v| v.parse::<u16>().is_ok())
            {
                return Err("expected an explicit NVIDIA sm_NN target".into());
            }
            Some(run(Command::new(&self.nvcc)
                .args([
                    "--std=c++17",
                    "--diag-suppress=550",
                    "--fmad=false",
                    "--split-compile=2",
                    "--cubin",
                    "-arch",
                    arch,
                    "-I",
                ])
                .arg(&self.out)
                .arg(&input)
                .arg("-o")
                .arg(self.out.join(format!("{binary}.cubin"))))?)
        } else {
            None
        };
        let times = serde_json::json!({
            "arch":self.arch,"setup_s":setup_s,"build_wall_s":started.elapsed().as_secs_f64(),
            "rumoca_s":rumoca.elapsed_s,"host_s":host.as_ref().map(|h|h.elapsed_s),"cuda_s":cuda.as_ref().map(|c| c.elapsed_s),
            "commands":{"rumoca":rumoca,"host":host,"cuda":cuda},
            "nvcc_prepend_flags":env::var("NVCC_PREPEND_FLAGS").ok(),
            "nvcc_append_flags":env::var("NVCC_APPEND_FLAGS").ok(),
            "nvcc_ccbin":env::var("NVCC_CCBIN").ok()
        });
        fs::write(
            self.out.join("build.json"),
            serde_json::to_vec_pretty(&times)?,
        )?;
        println!("{times}");
        Ok(())
    }
}
