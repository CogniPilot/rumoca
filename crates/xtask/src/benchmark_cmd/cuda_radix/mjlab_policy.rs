// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Generate the Modelica learner and verify a captured MJLab PPO update.
//! Old Pollen 3750 captures contain only the actor and critic forwards.

use super::{
    CallPrecision, checked, compile_with_roots, prepare_resident_target, resident_sources,
};
use crate::benchmark_cmd::cuda_builds::{BuildOptions, Builds};
use anyhow::Result;
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
    time::Instant,
};

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct PolicyArgs {
    compiler: PathBuf,
    output: PathBuf,
    #[command(flatten)]
    build: BuildOptions,
    /// Use the CUDA compiler from the project's ci-template-cuda shell.
    #[arg(long, default_value = "nvcc")]
    nvcc: PathBuf,
    #[arg(long, default_value = "sm_86")]
    arch: String,
    /// Compare all actor and critic layers, plus gradients and Adam for complete captures.
    #[arg(long, requires_all = ["capture", "cublas_lt"])]
    check: bool,
    /// Tensors from mjlab-agibot --capture-policy or microduck-pollen --capture.
    #[arg(long, requires = "check")]
    capture: Option<PathBuf>,
    /// cuBLASLt shared library used by the pinned comparison.
    #[arg(long, requires = "check")]
    cublas_lt: Option<PathBuf>,
    /// Compile a split-observation RSL-RL 5.0.1 learner without a replay.
    #[arg(long = "rsl-5-0-1", num_args=3, value_names=["ACTOR", "CRITIC", "ACTIONS"], conflicts_with="capture")]
    rsl_layout: Vec<usize>,
    /// Also build the device sampler using the CUDA Toolkit cuRAND headers.
    #[arg(long)]
    curand_include: Option<PathBuf>,
}

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct SamplerArgs {
    output: PathBuf,
    #[arg(long)]
    curand_include: PathBuf,
    #[arg(long, default_value = "nvcc")]
    nvcc: PathBuf,
    #[arg(long, default_value = "sm_86")]
    arch: String,
}

impl SamplerArgs {
    pub(super) fn compile(&self, root: &Path) -> Result<()> {
        let fixture = root.join("examples/benchmarks/agibot_speed");
        self.build(&fixture)?;
        Ok(())
    }

    fn build(&self, fixture: &Path) -> Result<()> {
        let source = fs::read_to_string(fixture.join("mlp_sampling.cu.jinja"))?;
        anyhow::ensure!(
            !["{{", "{%", "{#"]
                .iter()
                .any(|token| source.contains(*token)),
            "sampler compilation requires a literal template"
        );
        fs::create_dir(&self.output)?;
        fs::create_dir(self.output.join("generated"))?;
        fs::write(self.output.join("generated/mlp_sampling.cu"), source)?;
        let mut command = Command::new(&self.nvcc);
        super::super::cuda_builds::split_compile(&mut command);
        // Sampling needs the Toolkit's fused Box-Muller arithmetic.
        command
            .arg(format!("-arch={}", self.arch))
            .arg("-DCCCL_DISABLE_FP16_SUPPORT")
            .arg("-I")
            .arg(&self.curand_include);
        compile_module(command, &self.output, "mlp_sampling")?;
        Ok(())
    }
}

fn compile(policy: &PolicyArgs, output: &Path, stem: &str) -> Result<PathBuf> {
    let mut command = Command::new(&policy.nvcc);
    command
        .arg(format!("-arch={}", policy.arch))
        .arg("--fmad=false");
    compile_module(command, output, stem)
}

fn compile_module(mut command: Command, output: &Path, stem: &str) -> Result<PathBuf> {
    let generated = output.join("generated");
    let cubin = output.join(format!("{stem}.cubin"));
    command.args(["--std=c++17", "-O3", "--ftz=false", "--cubin"]);
    checked(
        command
            .arg(generated.join(format!("{stem}.cu")))
            .arg("-o")
            .arg(&cubin),
    )?;
    Ok(cubin)
}

fn compile_reverse_stage(
    root: &Path,
    policy: &PolicyArgs,
    fixture: &Path,
    output: &Path,
    model: &str,
    stage: &str,
    actions: Option<usize>,
) -> Result<PathBuf> {
    let build = output.join(stage);
    std::fs::create_dir(&build)?;
    let stem = format!("mlp_{stage}");
    let code = format!("{stem}.cu");
    let mut files = vec![code.as_str()];
    if stage == "gradient" {
        files.extend(["mlp_clip.cuh", "mlp_rollout.cuh"]);
    }
    prepare_resident_target(
        root,
        fixture,
        &build.join("target"),
        CallPrecision::Binary32,
        &format!("{stem}_owners.cuh"),
        &files,
    )?;
    let sources = resident_sources::stage(&root.join("modelica/Rumoca"), &build)?;
    if let Some(actions) = actions {
        let name = format!("{model}Rsl501");
        let head = if stage == "gradient" {
            format!(",actionCount={actions}")
        } else {
            String::new()
        };
        fs::write(
            build.join(format!("{name}.mo")),
            format!(
                "within;\nmodel {name}\n  extends {model}(rslVersion=50001{head});\nend {name};\n"
            ),
        )?;
        compile_with_roots(
            &policy.compiler,
            &build,
            &build,
            &name,
            &[&fixture.join(format!("{model}.mo")), &sources],
        )?;
    } else {
        compile_with_roots(&policy.compiler, &build, fixture, model, &[&sources])?;
    }
    compile(policy, &build, &stem)
}

fn split_layout(text: &str) -> Result<[usize; 3]> {
    let dims = text
        .split_whitespace()
        .map(str::parse)
        .collect::<Result<Vec<usize>, _>>()?;
    split_dimensions(&dims)
}

fn split_dimensions(dims: &[usize]) -> Result<[usize; 3]> {
    let &[actor, critic, actions] = dims else {
        anyhow::bail!("Expected actor inputs, critic inputs and action count");
    };
    anyhow::ensure!(
        (2..128).contains(&actor) && (2..128).contains(&critic) && (3..32).contains(&actions),
        "Unsupported split observations or action reduction width: {dims:?}"
    );
    Ok([actor, critic, actions])
}

fn compile_pollen(root: &Path, policy: &PolicyArgs, fixture: &Path) -> Result<()> {
    anyhow::ensure!(
        policy.curand_include.is_none() || !policy.rsl_layout.is_empty(),
        "Captured split-observation checks use the original random draws"
    );
    let output = &policy.output;
    let (widths, actions) = if !policy.rsl_layout.is_empty() {
        let [actor, critic, actions] = split_dimensions(&policy.rsl_layout)?;
        ([actor, critic], Some(actions))
    } else if let Some(capture) = &policy.capture
        && capture.join("rsl_5_0_1.txt").try_exists()?
    {
        anyhow::ensure!(
            !capture.join("pollen_3750.txt").try_exists()?,
            "Conflicting policy formats"
        );
        let [actor, critic, actions] =
            split_layout(&fs::read_to_string(capture.join("rsl_5_0_1.txt"))?)?;
        ([actor, critic], Some(actions))
    } else {
        ([61, 76], None)
    };
    let mut builds = Builds::default();
    let [actor, critic] = [("actor", widths[0]), ("critic", widths[1])].map(|(network, width)| {
        builds.submit(move || {
            compile_pollen_network(root, policy, fixture, &output.join(network), width)
        })
    });
    let reverse = actions.map(|n| schedule_reverse(&mut builds, root, policy, fixture, Some(n)));
    let sampler = policy
        .curand_include
        .as_ref()
        .map(|_| builds.submit(move || compile_sampler(policy, fixture)));
    builds.run(&policy.build, false);
    actor.finish()?;
    critic.finish()?;
    if let Some(finish) = reverse {
        finish()?;
    }
    if let Some(job) = sampler {
        let name = "mlp_sampling.cubin";
        fs::rename(job.finish()?.join(name), output.join(name))?;
    }
    Ok(())
}

fn compile_pollen_network(
    root: &Path,
    policy: &PolicyArgs,
    fixture: &Path,
    build: &Path,
    width: usize,
) -> Result<PathBuf> {
    std::fs::create_dir(build)?;
    prepare_resident_target(
        root,
        fixture,
        &build.join("target"),
        CallPrecision::Binary32,
        "mlp_owners.cuh",
        &["mlp.cu"],
    )?;
    let model = format!("PollenPolicy{width}");
    std::fs::write(
        build.join(format!("{model}.mo")),
        format!(
            "within;\nmodel {model}\n  extends MjlabPolicy(observationWidth={width});\nend {model};\n"
        ),
    )?;
    compile_with_roots(
        &policy.compiler,
        build,
        build,
        &model,
        &[&fixture.join("MjlabPolicy.mo")],
    )?;
    compile(policy, build, "mlp")
}

fn generate_policy(root: &Path, policy: &PolicyArgs, fixture: &Path, output: &Path) -> Result<()> {
    prepare_resident_target(
        root,
        fixture,
        &output.join("target"),
        CallPrecision::Binary32,
        "mlp_owners.cuh",
        &["mlp.cu", "mlp_sampling.cu"],
    )?;
    compile_with_roots(&policy.compiler, output, fixture, "MjlabPolicy", &[])
}

// The sampler has no Modelica substitutions. Compile a private copy while
// rendering the policy and publish it only if both source files agree.
fn compile_sampler(policy: &PolicyArgs, fixture: &Path) -> Result<PathBuf> {
    let sampler = SamplerArgs {
        output: policy.output.join("sampler"),
        curand_include: policy
            .curand_include
            .clone()
            .ok_or_else(|| anyhow::anyhow!("missing cuRAND headers"))?,
        nvcc: policy.nvcc.clone(),
        arch: policy.arch.clone(),
    };
    sampler.build(fixture)?;
    Ok(sampler.output)
}

fn publish_sampler(build: &Path, output: &Path) -> Result<()> {
    let file = "generated/mlp_sampling.cu";
    anyhow::ensure!(
        fs::read(build.join(file))? == fs::read(output.join(file))?,
        "sampler source differs from the generated MJLab policy"
    );
    fs::rename(
        build.join("mlp_sampling.cubin"),
        output.join("mlp_sampling.cubin"),
    )?;
    Ok(())
}

fn compile_schedule(
    root: &Path,
    policy: &PolicyArgs,
    fixture: &Path,
    output: &Path,
) -> Result<PathBuf> {
    let sched = output.join("schedule");
    std::fs::create_dir(&sched)?;
    prepare_resident_target(
        root,
        fixture,
        &sched.join("target"),
        CallPrecision::Binary64,
        "mlp_schedule_owners.cuh",
        &["mlp_schedule.cu"],
    )?;
    compile_with_roots(&policy.compiler, &sched, fixture, "MjlabSchedule", &[])?;
    compile(policy, &sched, "mlp_schedule")
}

pub(super) fn schedule_agibot<'a>(
    builds: &mut Builds<'a>,
    root: &'a Path,
    policy: &'a PolicyArgs,
    fixture: &'a Path,
) -> impl FnOnce() -> Result<()> + use<> {
    let output = &policy.output;
    let sampler = policy
        .curand_include
        .as_ref()
        .map(|_| builds.submit(move || compile_sampler(policy, fixture)));
    let actor = builds.submit(move || {
        generate_policy(root, policy, fixture, output)?;
        compile(policy, output, "mlp")
    });
    let reverse = schedule_reverse(builds, root, policy, fixture, None);
    let directory = output.clone();
    move || {
        actor.finish()?;
        if let Some(job) = sampler {
            publish_sampler(&job.finish()?, &directory)?;
        }
        reverse()
    }
}

fn schedule_reverse<'a>(
    builds: &mut Builds<'a>,
    root: &'a Path,
    policy: &'a PolicyArgs,
    fixture: &'a Path,
    actions: Option<usize>,
) -> impl FnOnce() -> Result<()> + use<> {
    let output = &policy.output;
    let gradient = builds.submit(move || {
        compile_reverse_stage(
            root,
            policy,
            fixture,
            output,
            "MjlabGradient",
            "gradient",
            actions,
        )
    });
    let returns = builds.submit(move || {
        compile_reverse_stage(
            root,
            policy,
            fixture,
            output,
            "MjlabReturns",
            "returns",
            actions,
        )
    });
    let schedule = builds.submit(move || compile_schedule(root, policy, fixture, output));
    move || {
        gradient.finish()?;
        returns.finish()?;
        schedule.finish()?;
        Ok(())
    }
}

pub(super) fn training(
    compiler: &Path,
    arch: &str,
    update: &[PathBuf],
    tools: &[PathBuf],
) -> Result<Option<PolicyArgs>> {
    if tools.is_empty() {
        return Ok(None);
    }
    let ([output, _, _], [nvcc, include]) = (update, tools) else {
        anyhow::bail!(
            "--build-mjlab-policy NVCC12 CURAND_INCLUDE requires --mjlab-update BUILD CAPTURE CUBLAS_LT"
        );
    };
    let mut policy = PolicyArgs {
        compiler: compiler.into(),
        output: output.clone(),
        build: BuildOptions::default(),
        nvcc: nvcc.clone(),
        arch: arch.into(),
        curand_include: Some(include.clone()),
        check: false,
        capture: None,
        cublas_lt: None,
        rsl_layout: Vec::new(),
    };
    prepare_output(&mut policy)?;
    Ok(Some(policy))
}

fn prepare_output(policy: &mut PolicyArgs) -> Result<()> {
    let version = Command::new(&policy.nvcc).arg("--version").output()?;
    anyhow::ensure!(
        version.status.success() && String::from_utf8_lossy(&version.stdout).contains("V12.9.86"),
        "The pinned policy's expm1f needs NVCC 12.9.86 from .#ci-template-cuda"
    );
    std::fs::create_dir(&policy.output)?;
    policy.output = policy.output.canonicalize()?;
    Ok(())
}

pub(super) fn run(root: &Path, args: &PolicyArgs) -> Result<()> {
    let start = Instant::now();
    let mut policy = args.clone();
    prepare_output(&mut policy)?;
    let fixture = root.join("examples/benchmarks/agibot_speed");
    let split_capture = match &policy.capture {
        Some(path) => {
            path.join("pollen_3750.txt").try_exists()? || path.join("rsl_5_0_1.txt").try_exists()?
        }
        None => false,
    };
    let workload = if split_capture || !policy.rsl_layout.is_empty() {
        compile_pollen(root, &policy, &fixture)?;
        "Pollen"
    } else {
        let mut builds = Builds::default();
        let finish = schedule_agibot(&mut builds, root, &policy, &fixture);
        builds.run(&policy.build, false);
        finish()?;
        "MJLab"
    };
    println!(
        "{workload} policy CUDA build {:.3} s (excludes replay)",
        start.elapsed().as_secs_f64()
    );
    if let (Some(capture), Some(library)) = (&policy.capture, &policy.cublas_lt) {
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
                    "mjlab_policy",
                    "--",
                ])
                .arg(&policy.output)
                .arg(capture)
                .arg(library),
        )?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    #[test]
    fn split_policy_dimensions_are_validated_before_compilation() {
        assert_eq!(super::split_layout("65 80 15\n").unwrap(), [65, 80, 15]);
        assert_eq!(super::split_layout("57 69 13").unwrap(), [57, 69, 13]);
        for invalid in [
            "65 15",
            "65 80 15 1",
            "128 80 15",
            "65 80 32",
            "61 76 0",
            "65 80 33",
        ] {
            assert!(super::split_layout(invalid).is_err());
        }
        assert_eq!(super::split_layout("61 76 14").unwrap(), [61, 76, 14]);
    }
}
