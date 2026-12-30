// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Stage whole Modelica files for resident kernels. Preserve package paths for
//! strict within-clause validation and leave full source trees available for audits.

use anyhow::{Context, Result};
use std::{
    fs,
    path::{Path, PathBuf},
};

const OPERATORS: &str = "Benchmarks/MuJoCo/Warp";
const SHARED: &[&str] = &[
    "package.mo",
    "Benchmarks/package.mo",
    "Benchmarks/MuJoCo/package.mo",
    "Benchmarks/MuJoCo/ConstraintState.mo",
    "MathUtilities/package.mo",
    "MathUtilities/fusedMultiplyAdd.mo",
];

const WALKING: &[&str] = &[
    "Benchmarks/MuJoCo/Examples/package.mo",
    "Benchmarks/MuJoCo/Examples/MicroDuckLayout.mo",
    "Benchmarks/MuJoCo/Examples/MicroDuckWalkingHessian.mo",
];

const SIGNALS: &[&str] = &[
    "package.mo",
    "Actuators/package.mo",
    "Actuators/ParallelTransmission.mo",
    "Actuators/sampleDelay.mo",
    "LinearAlgebra/package.mo",
    "LinearAlgebra/solve.mo",
    "LinearAlgebra/SymmetricMatrix/package.mo",
    "LieGroups/package.mo",
    "LieGroups/SO3/package.mo",
    "LieGroups/SO3/Quat/package.mo",
    "LieGroups/SO3/Quat/inverse.mo",
    "LieGroups/SO3/Quat/normalize.mo",
    "LieGroups/SO3/Quat/rotate.mo",
    "LieGroups/SO3/Quat/to_DCM.mo",
    "ReinforcementLearning/package.mo",
    "ReinforcementLearning/VelocityTracking.mo",
];

const AGIBOT: &[&str] = &[
    "package.mo",
    "Entities/package.mo",
    "Entities/AgibotA3Ultra/package.mo",
    "Entities/AgibotA3Ultra/AnkleJacobianTables.mo",
    "Entities/AgibotA3Ultra/SonicActuators.mo",
    "Entities/AgibotA3Ultra/VelocityTask.mo",
];

// VelocityTask's gait phase uses Modelica.Constants.pi. Retain its original
// definition and imports, including the Modelica.Math.asin implementation.
const SIGNAL_MSL: &[&str] = &[
    "package.mo",
    "Icons.mo",
    "Constants.mo",
    "Units.mo",
    "Math/package.mo",
    "Math/Polynomials.mo",
    "Utilities/package.mo",
    "Utilities/Streams.mo",
    "Utilities/Strings.mo",
    "Utilities/Types.mo",
];

pub(super) fn modelica(msl: &Path, files: &[&str]) -> Option<PathBuf> {
    [
        msl.join("Modelica 4.1.0"),
        msl.join("Modelica"),
        msl.to_owned(),
    ]
    .into_iter()
    .find(|path| files.iter().all(|file| path.join(file).is_file()))
}

pub(super) fn subset(library: &Path, package: &Path, paths: &[&str]) -> Result<()> {
    for path in paths {
        let path = Path::new(path);
        fs::create_dir_all(package.join(path.parent().context("package directory")?))?;
        copy(library, package, path)?;
    }
    Ok(())
}

/// The hosted action and both PPO horizons use the same checked PPO package.
/// The selected functions do not reach the MSL-dependent sampling path.
pub(super) fn hosted(library: &Path, output: &Path, actor: bool) -> Result<PathBuf> {
    let sources = output.join("sources");
    fs::create_dir(&sources)?;
    let package = sources.join("Rumoca");
    subset(
        library,
        &package,
        &[
            "package.mo",
            "ReinforcementLearning/package.mo",
            "ReinforcementLearning/Adam.mo",
            "ReinforcementLearning/PPO.mo",
            "ReinforcementLearning/Random.mo",
            "NeuralNetworks/package.mo",
            "NeuralNetworks/dense.mo",
        ],
    )?;
    if actor {
        copy(
            library,
            &package,
            Path::new("ReinforcementLearning/HostedPPO.mo"),
        )?;
    }
    Ok(package)
}

pub(super) fn signals(
    library: &Path,
    output: &Path,
    msl: &Path,
    full: bool,
) -> Result<Vec<PathBuf>> {
    let rumoca = library.join("Rumoca");
    let packs = library.join("packs");
    // Resolving Constants also evaluates the dependent machine constants.
    let services = [
        msl.join("ModelicaServices 4.1.0"),
        msl.join("ModelicaServices"),
    ]
    .into_iter()
    .find(|path| path.join("package.mo").is_file());
    let (Some(msl_package), Some(services)) =
        (modelica(msl, SIGNAL_MSL).filter(|_| !full), services)
    else {
        return Ok(vec![rumoca, packs, msl.to_owned()]);
    };
    let sources = output.join("sources");
    fs::create_dir(&sources)?;
    let mut roots = vec![
        sources.join("Rumoca"),
        sources.join("RumPakStd"),
        sources.join("Modelica"),
    ];
    subset(&rumoca, &roots[0], SIGNALS)?;
    subset(&packs.join("RumPakStd"), &roots[1], AGIBOT)?;
    subset(&msl_package, &roots[2], SIGNAL_MSL)?;
    // Keep the complete single-file ModelicaServices package local. Other
    // distributions may have additional resources so keep their original root.
    let mut files = Vec::new();
    for entry in fs::read_dir(&services)? {
        let entry = entry?;
        match entry.file_name().to_str() {
            Some("package.mo") => files.push("package.mo"),
            Some("package.order") => files.push("package.order"),
            _ => {
                roots.push(services);
                return Ok(roots);
            }
        }
    }
    let staged = sources.join("ModelicaServices");
    subset(&services, &staged, &files)?;
    roots.push(staged);
    Ok(roots)
}

pub(in crate::benchmark_cmd) fn walking(
    library: &Path,
    output: &Path,
    msl: &Path,
    model: &str,
    full: bool,
) -> Result<Vec<PathBuf>> {
    let rumoca = library.join("Rumoca");
    let sources = output.join("sources");
    if !full && model == "MicroDuckWalkingServo" {
        fs::create_dir(&sources)?;
        let package = sources.join("Rumoca");
        subset(
            &rumoca,
            &package,
            &[
                "package.mo",
                "Actuators/package.mo",
                "Actuators/BamServos.mo",
                "MathUtilities/package.mo",
                "MathUtilities/fusedMultiplyAdd.mo",
            ],
        )?;
        return Ok(vec![package]);
    }
    // MuJoCo.Examples extends Modelica.Icons.ExamplesPackage.
    let icons = &["package.mo", "Icons.mo"];
    let Some(msl_package) = modelica(msl, icons).filter(|_| !full) else {
        return Ok(vec![rumoca, msl.to_owned()]);
    };
    let package = stage(&rumoca, output)?;
    subset(&rumoca, &package, WALKING)?;
    let modelica = sources.join("Modelica");
    subset(&msl_package, &modelica, icons)?;
    Ok(vec![package, modelica])
}

pub(in crate::benchmark_cmd) fn stage(library: &Path, output: &Path) -> Result<PathBuf> {
    let sources = output.join("sources");
    fs::create_dir(&sources)?;
    let package = sources.join("Rumoca");
    subset(library, &package, SHARED)?;
    let operators = library.join(OPERATORS);
    for entry in walkdir::WalkDir::new(&operators).sort_by_file_name() {
        let entry = entry?;
        let path = entry.path();
        if entry.file_type().is_file()
            && (path.extension().is_some_and(|ext| ext == "mo")
                || entry.file_name() == "package.order")
        {
            let relative = path.strip_prefix(library)?;
            fs::create_dir_all(package.join(relative.parent().context("operator directory")?))?;
            copy(library, &package, relative)?;
        }
    }
    Ok(package)
}

fn copy(library: &Path, package: &Path, path: &Path) -> Result<()> {
    fs::copy(library.join(path), package.join(path))
        .with_context(|| format!("stage Modelica source {}", path.display()))?;
    Ok(())
}

/// The compiler reads every .mo sibling of an entry outside a package. Give
/// resident models their own compile unit with just their local dependencies.
/// Full library roots retain the original directory, including all siblings.
pub(in crate::benchmark_cmd) fn local_entry(
    source: &Path,
    output: &Path,
    first_root: Option<&Path>,
) -> Result<PathBuf> {
    if first_root.is_some_and(|root| root != output.join("sources/Rumoca")) {
        return Ok(source.to_owned());
    }
    let fixture = source.parent().context("benchmark source directory")?;
    let file = source.file_name().context("benchmark source name")?;
    let siblings: &[&str] = match file.to_str() {
        Some(
            "G1ConstrainedInterval.mo"
            | "G1Control.mo"
            | "G1Split.mo"
            | "G1IsolatedStep.mo"
            | "G1SmoothCheck.mo"
            | "G1NewtonCheck.mo"
            | "G1ContactCheck.mo",
        ) => &["DeviceRounding.mo"],
        Some("G1Carry.mo" | "G1CarryTask.mo" | "G1FootGuards.mo") => &[
            "G1Sensitivity.mo",
            "G1Tree.mo",
            "G1Tiles.mo",
            "G1Split.mo",
            "DeviceRounding.mo",
            "G1CarryData.mo",
            "CarryPayload.mo",
        ],
        Some("G1Sensitivity.mo") => &["G1Tree.mo", "G1Tiles.mo", "G1Split.mo", "DeviceRounding.mo"],
        Some("G1Tree.mo") => &["G1Tiles.mo", "G1Split.mo", "DeviceRounding.mo"],
        Some("G1Tiles.mo") => &["G1Split.mo", "DeviceRounding.mo"],
        Some("Agibot089NewtonCooperativeSearch.mo") => &["Agibot089NewtonTileProducts.mo"],
        Some("Agibot089ResidentNewtonInit.mo") => &["Agibot089NewtonRows.mo"],
        Some("Agibot089ConvexPublication.mo") => &["Agibot089PlaneCapsule.mo"],
        Some("Agibot089ConvexManifold.mo") => &[
            "Agibot089ConvexSupport.mo",
            "Agibot089ConvexGjk.mo",
            "Agibot089ConvexEpa.mo",
        ],
        _ => &[],
    };
    let local = output.join("local");
    fs::create_dir(&local)?;
    copy(fixture, &local, Path::new(file))?;
    subset(fixture, &local, siblings)?;
    if file == "G1FootGuards.mo" {
        subset(fixture, &local, &["G1CarryTask.mo"])?;
    }
    if file == "G1Tiles.mo" || siblings.contains(&"G1Tiles.mo") {
        subset(fixture, &local, &["HingeRig.mo"])?;
    }
    if fixture.join("A3CarryPlant.mo").is_file() {
        subset(fixture, &local, &["A3CarryPlant.mo"])?;
    } else if siblings.contains(&"G1CarryData.mo") {
        subset(fixture, &local, &["G1Joystick.mo"])?;
    }
    Ok(local.join(file))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn carry_entries_include_the_g1_neutral_pose() -> Result<()> {
        let fixture =
            Path::new(env!("CARGO_MANIFEST_DIR")).join("../../examples/benchmarks/unitree_g1");
        for model in ["G1Carry.mo", "G1CarryTask.mo", "G1FootGuards.mo"] {
            let output = tempfile::tempdir()?;
            let entry = local_entry(&fixture.join(model), output.path(), None)?;
            for dependency in ["HingeRig.mo", "G1CarryData.mo", "G1Joystick.mo"] {
                assert_eq!(
                    fs::read(entry.with_file_name(dependency))?,
                    fs::read(fixture.join(dependency))?
                );
            }
        }
        Ok(())
    }

    #[test]
    fn isolated_entry_preserves_siblings_required_by_each_model() -> Result<()> {
        let fixture =
            Path::new(env!("CARGO_MANIFEST_DIR")).join("../../examples/benchmarks/agibot_speed");
        for (model, dependency) in [
            (
                "Agibot089NewtonCooperativeSearch",
                "Agibot089NewtonTileProducts",
            ),
            ("Agibot089ResidentNewtonInit", "Agibot089NewtonRows"),
            ("Agibot089ConvexPublication", "Agibot089PlaneCapsule"),
            ("Agibot089ConvexManifold", "Agibot089ConvexEpa"),
        ] {
            let output = tempfile::tempdir()?;
            let source = fixture.join(format!("{model}.mo"));
            let root = output.path().join("sources/Rumoca");
            let entry = local_entry(&source, output.path(), Some(&root))?;
            assert_eq!(fs::read(&entry)?, fs::read(&source)?);
            let sibling = format!("{dependency}.mo");
            assert_eq!(
                fs::read(entry.with_file_name(&sibling))?,
                fs::read(fixture.join(sibling))?
            );
            assert!(!entry.with_file_name("MjlabPolicy.mo").exists());
            assert!(local_entry(&source, output.path(), Some(&root)).is_err());
        }
        Ok(())
    }

    #[test]
    fn full_roots_keep_siblings_and_rootless_learner_gets_just_the_entry() -> Result<()> {
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let source = root.join("examples/benchmarks/agibot_speed/MjlabPolicy.mo");
        let output = tempfile::tempdir()?;
        assert_eq!(
            local_entry(&source, output.path(), Some(&root.join("modelica/Rumoca")))?,
            source
        );
        let entry = local_entry(&source, output.path(), None)?;
        assert_eq!(fs::read(entry)?, fs::read(source)?);
        assert_eq!(fs::read_dir(output.path().join("local"))?.count(), 1);
        Ok(())
    }

    #[test]
    fn hosted_action_and_update_have_independent_source_trees() -> Result<()> {
        let library = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../modelica/Rumoca");
        let output = tempfile::tempdir()?;
        let update = output.path().join("update");
        fs::create_dir(&update)?;
        let actor = hosted(&library, output.path(), true)?;
        let learner = hosted(&library, &update, false)?;
        let action = "ReinforcementLearning/HostedPPO.mo";
        assert_eq!(
            fs::read(actor.join(action))?,
            fs::read(library.join(action))?
        );
        assert!(!learner.join(action).exists());
        let ppo = "ReinforcementLearning/PPO.mo";
        for tree in [actor, learner] {
            assert_eq!(fs::read(tree.join(ppo))?, fs::read(library.join(ppo))?);
            assert!(!tree.join("Benchmarks").exists());
        }
        assert!(hosted(&library, &update, false).is_err());
        Ok(())
    }

    #[test]
    fn walking_roots_are_specific_to_contact_and_servo() -> Result<()> {
        let library = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../modelica");
        let output = tempfile::tempdir()?;
        let root = output.path();
        let msl = root.join("Modelica");
        fs::create_dir(&msl)?;
        fs::write(msl.join("package.mo"), "package Modelica end Modelica;")?;
        fs::write(
            msl.join("Icons.mo"),
            "within Modelica; package Icons end Icons;",
        )?;
        let contact = walking(&library, root, &msl, "MicroDuckWalkingContact", false)?;
        assert_eq!(contact.len(), 2);
        assert!(
            contact[0]
                .join("Benchmarks/MuJoCo/Examples/MicroDuckLayout.mo")
                .is_file()
        );
        assert!(contact[1].join("Icons.mo").is_file());
        assert!(!contact[0].join("Actuators").exists());
        let servo = tempfile::tempdir()?;
        let roots = walking(&library, servo.path(), &msl, "MicroDuckWalkingServo", false)?;
        assert_eq!(roots.len(), 1);
        assert!(roots[0].join("Actuators/BamServos.mo").is_file());
        assert!(!roots[0].join("Benchmarks").exists());
        assert_eq!(
            walking(&library, root, &msl, "MicroDuckWalkingServo", true)?,
            [library.join("Rumoca"), msl]
        );
        Ok(())
    }

    #[test]
    fn signals_stage_unmodified_sources_or_use_full_roots() -> Result<()> {
        let library = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../modelica");
        let output = tempfile::tempdir()?;
        let root = output.path();
        let full = [
            library.join("Rumoca"),
            library.join("packs"),
            root.to_owned(),
        ];
        assert_eq!(signals(&library, root, root, false)?, full);
        for path in SIGNAL_MSL {
            let file = root.join("Modelica 4.1.0").join(path);
            fs::create_dir_all(file.parent().unwrap())?;
            fs::write(file, path)?;
        }
        assert_eq!(signals(&library, root, root, false)?, full);
        let services = root.join("ModelicaServices 4.1.0");
        fs::create_dir(&services)?;
        fs::write(
            services.join("package.mo"),
            "package ModelicaServices end ModelicaServices;",
        )?;
        assert_eq!(signals(&library, root, root, true)?, full);
        let roots = signals(&library, root, root, false)?;
        assert_eq!(roots.len(), 4);
        assert_eq!(roots[3], root.join("sources/ModelicaServices"));
        assert_eq!(
            fs::read(roots[3].join("package.mo"))?,
            fs::read(services.join("package.mo"))?
        );
        let task = "Entities/AgibotA3Ultra/VelocityTask.mo";
        assert_eq!(
            fs::read(roots[1].join(task))?,
            fs::read(full[1].join("RumPakStd").join(task))?
        );
        assert_eq!(fs::read(roots[2].join("Constants.mo"))?, b"Constants.mo");
        assert!(!roots[0].join("Benchmarks").exists());
        Ok(())
    }

    #[test]
    fn resident_sources_preserve_package_paths_and_bytes() -> Result<()> {
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../modelica/Rumoca");
        let output = tempfile::tempdir()?;
        let package = stage(&root, output.path())?;
        assert_eq!(package.file_name().unwrap(), "Rumoca");
        for path in SHARED.iter().copied().chain([
            "Benchmarks/MuJoCo/Warp/package.mo",
            "Benchmarks/MuJoCo/Warp/package.order",
            "Benchmarks/MuJoCo/Warp/NewtonArithmetic.mo",
            "Benchmarks/MuJoCo/Warp/ContactRows.mo",
        ]) {
            assert_eq!(fs::read(package.join(path))?, fs::read(root.join(path))?);
        }
        assert!(!package.join("Benchmarks/MuJoCo/Examples").exists());
        assert!(!package.join("MathUtilities/clip.mo").exists());
        assert!(stage(&root, output.path()).is_err());
        Ok(())
    }
}
