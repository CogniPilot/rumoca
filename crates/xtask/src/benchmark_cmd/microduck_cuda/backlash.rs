// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Build independent owners for the 34-DOF Pollen deployment.

use super::{Benchmark, Builds, CudaTarget, MicroduckCudaArgs};
use anyhow::Context;
use anyhow::{Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    time::Instant,
};

impl MicroduckCudaArgs {
    pub(super) fn build_cubins(&self) -> bool {
        !self.compile_only || self.assemble
    }
}

#[derive(clap::ValueEnum, Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Stage {
    Kinematics,
    Forces,
    Inertia,
    Broadphase,
    Integration,
    BoxMesh,
    Heightfield,
    Constraint,
    Newton,
    Sensors,
}

impl Stage {
    pub(super) fn template(self) -> (&'static str, &'static str) {
        match self {
            Self::Kinematics => (
                "backlash_kinematics.cu.jinja",
                "backlash_kinematics_owners.cuh.jinja",
            ),
            Self::Forces => (
                "backlash_forces.cu.jinja",
                "backlash_forces_owners.cuh.jinja",
            ),
            Self::Inertia => (
                "backlash_inertia.cu.jinja",
                "backlash_inertia_owners.cuh.jinja",
            ),
            Self::Broadphase => (
                "backlash_broadphase.cu.jinja",
                "backlash_broadphase_owners.cuh.jinja",
            ),
            Self::BoxMesh => (
                "backlash_box_mesh.cu.jinja",
                "backlash_box_mesh_owners.cuh.jinja",
            ),
            Self::Heightfield => (
                "backlash_heightfield.cu.jinja",
                "backlash_heightfield_owners.cuh.jinja",
            ),
            Self::Constraint => (
                "backlash_constraint.cu.jinja",
                "backlash_constraint_owners.cuh.jinja",
            ),
            Self::Newton => (
                "backlash_newton.cu.jinja",
                "backlash_newton_owners.cuh.jinja",
            ),
            Self::Sensors => (
                "backlash_sensors.cu.jinja",
                "backlash_sensors_owners.cuh.jinja",
            ),
            Self::Integration => (
                "backlash_integration.cu.jinja",
                "backlash_integration_owners.cuh.jinja",
            ),
        }
    }

    pub(super) fn names(self) -> (&'static str, &'static str) {
        match self {
            Self::Kinematics => ("kinematics", "BacklashKinematics"),
            Self::Forces => ("forces", "BacklashForces"),
            Self::Inertia => ("inertia", "BacklashInertia"),
            Self::Broadphase => ("broadphase", "BacklashBroadphase"),
            Self::Integration => ("integration", "BacklashIntegration"),
            Self::BoxMesh => ("box-mesh", "BacklashBoxMesh"),
            Self::Heightfield => ("heightfield", "BacklashHeightField"),
            Self::Constraint => ("constraint", "BacklashConstraint"),
            Self::Newton => ("newton", "BacklashNewton"),
            Self::Sensors => ("sensors", "BacklashSensors"),
        }
    }

    pub(super) fn for_model(model: &str) -> Option<Self> {
        use clap::ValueEnum;
        Self::value_variants()
            .iter()
            .copied()
            .find(|stage| stage.names().1 == model)
    }

    pub(super) fn local_entry(self, src: &Path, dir: &Path) -> Result<PathBuf> {
        let training = src.parent().context("Backlash source directory")?;
        let unit = dir.join("local");
        fs::create_dir(&unit)?;
        let entry = unit.join(src.file_name().context("Backlash entry name")?);
        fs::copy(src, &entry)?;
        match self {
            Self::Broadphase | Self::BoxMesh | Self::Heightfield => {
                let shared = training
                    .parent()
                    .context("benchmark root")?
                    .join("agibot_speed");
                for suffix in ["Support", "Gjk", "Epa", "Manifold"] {
                    let name = format!("Agibot089Convex{suffix}.mo");
                    fs::copy(shared.join(&name), unit.join(name))?;
                }
                for name in ["PollenConvex.mo", "PollenManifold.mo"] {
                    fs::copy(training.join(name), unit.join(name))?;
                }
            }
            Self::Sensors => {
                let name = "PollenReward.mo";
                fs::copy(training.join(name), unit.join(name))?;
            }
            Self::Integration => {
                let name = "PollenImplicitDerivative.mo";
                fs::copy(training.join(name), unit.join(name))?;
            }
            _ => {}
        }
        Ok(entry)
    }

    fn compile(self, bench: &Benchmark, args: &MicroduckCudaArgs) -> Result<()> {
        let (stage, model) = self.names();
        let dir = args.output.join(stage);
        fs::create_dir(&dir)?;
        bench.stage_target(&dir.join("target"), CudaTarget::Backlash(self))?;
        if matches!(self, Self::BoxMesh | Self::Heightfield) {
            let frames = fs::read_to_string(bench.training.join("walking_self_frames.cuh.jinja"))?;
            let path = dir.join("target").join(self.template().0);
            let body = fs::read_to_string(&path)?;
            fs::write(path, format!("{frames}\n{body}"))?;
        }
        super::super::compile_cuda_scene(
            &format!("microduck/backlash-{stage}"),
            args.build_cubins(),
            || bench.compile(&dir, model, &bench.training.join(format!("{model}.mo"))),
            || bench.compile_cubin(&dir, model, &format!("{stage}.cubin")),
        )
    }
}

pub(super) fn build(bench: &Benchmark, args: &MicroduckCudaArgs) -> Result<()> {
    ensure!(
        args.convex_local_bytes.is_none()
            || args
                .backlash
                .iter()
                .any(|s| matches!(s, Stage::BoxMesh | Stage::Heightfield)),
        "--convex-local-bytes needs box-mesh or heightfield"
    );
    let mut builds = Builds::default();
    let mut jobs = Vec::new();
    for (i, &stage) in args.backlash.iter().enumerate() {
        ensure!(
            !args.backlash[..i].contains(&stage),
            "duplicate Backlash stage {stage:?}"
        );
        jobs.push(builds.submit(move || stage.compile(bench, args)));
    }
    let start = Instant::now();
    fs::create_dir(&args.output)?;
    builds.run(&args.build, false);
    for job in jobs {
        job.finish()?;
    }
    let product = if args.build_cubins() {
        "cubins"
    } else {
        "CUDA sources"
    };
    println!(
        "microduck/backlash {} stages, Modelica to {product}, wall time {:.3} s",
        args.backlash.len(),
        start.elapsed().as_secs_f64()
    );
    Ok(())
}
