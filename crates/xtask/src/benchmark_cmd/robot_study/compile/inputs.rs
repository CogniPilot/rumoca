// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the study's prepared templates and Modelica files to the benchmark workload.
//! Require exact coverage so a missing or newly added stage cannot silently
//! change the workload of the compilation benchmark.

use super::{Args, Stage};
use crate::benchmark_cmd::{
    cuda_radix::resident_sources,
    robot_study::{self, Case, Engine, Method, Plan, Robot},
};
use anyhow::{Context, Result, ensure};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    path::{Path, PathBuf},
};

pub(super) const INVENTORY: &str = include_str!("stages.toml");
type Groups = BTreeMap<String, BTreeMap<String, String>>;

fn run_directory(dir: &Path, recorded: &Path) -> Result<PathBuf> {
    let mut runs = Vec::new();
    for file in fs::read_dir(dir).with_context(|| dir.display().to_string())? {
        let file = file?;
        if file.file_name().to_string_lossy().starts_with("run-") && file.file_type()?.is_dir() {
            runs.push(file.path());
        }
    }
    // An interrupted PPO case can leave several attempts. Only the accepted
    // one has the command log retained with the verified sample.
    if runs.len() > 1 && recorded.is_file() {
        let log = fs::read(recorded)?;
        runs.retain(|run| fs::read(run.join("commands.jsonl")).is_ok_and(|b| b == log));
    }
    ensure!(
        runs.len() == 1,
        "expected one prepared PPO run in {}",
        dir.display()
    );
    Ok(runs.remove(0))
}

fn layout(study: &Path, case: &Case, run: PathBuf) -> Vec<(PathBuf, &'static str)> {
    let modules = study.join("modules");
    let robot = format!("{:?}", case.robot).to_ascii_lowercase();
    if case.method == Method::NablaPo {
        return if case.robot == Robot::Microduck {
            vec![(modules.join(robot), "microduck")]
        } else {
            vec![
                (modules.join(robot), "carry"),
                (modules.join("learner"), "learner"),
            ]
        };
    }
    let binned = (modules.join("ppo-binned"), "ppo-binned");
    match case.robot {
        Robot::Agibot => vec![
            (modules.join("ppo-agibot"), "ppo-agibot"),
            binned,
            (run.clone(), "ppo-agibot-run"),
            (run, "mlp"),
        ],
        Robot::G1 => vec![(run.clone(), "ppo-g1-run"), (run, "mlp")],
        Robot::Microduck => vec![(run, "ppo-microduck-run"), binned],
    }
}

pub(in super::super) fn models(case: &Case) -> Result<Vec<String>> {
    let groups: Groups = toml::from_str(INVENTORY)?;
    let mut models = Vec::new();
    for (_, key) in layout(Path::new(""), case, PathBuf::new()) {
        models.extend(
            groups
                .get(key)
                .context("unknown stage group")?
                .values()
                .cloned(),
        );
    }
    Ok(models)
}

fn groups(study: &Path, case: &Case) -> Result<Vec<(PathBuf, &'static str)>> {
    let run = if case.method == Method::Ppo {
        run_directory(
            &study.join("raw").join(case.id()),
            &study
                .join("evidence")
                .join(case.id())
                .join("commands.jsonl"),
        )?
    } else {
        PathBuf::new()
    };
    Ok(layout(study, case, run))
}

fn check_inventory(base: &Path, expected: &BTreeSet<PathBuf>) -> Result<()> {
    let mut actual = BTreeSet::new();
    for file in walkdir::WalkDir::new(base) {
        let file = file?;
        if file.path().ends_with("target/target.toml") {
            actual.insert(file.path().to_owned());
        }
    }
    ensure!(
        &actual == expected,
        "stage inventory differs in {}: {:?}",
        base.display(),
        actual.symmetric_difference(expected).collect::<Vec<_>>()
    );
    Ok(())
}

fn fixtures(
    groups: &Groups,
    parts: Vec<(PathBuf, &'static str)>,
) -> Result<Vec<(PathBuf, String)>> {
    let mut inventory = BTreeMap::<_, BTreeSet<_>>::new();
    let mut selected = Vec::new();
    for (dir, key) in parts {
        let expected = inventory.entry(dir.clone()).or_default();
        for (stage, model) in groups.get(key).context("unknown compile group")? {
            let path = if stage == "." {
                dir.clone()
            } else {
                dir.join(stage)
            };
            ensure!(
                expected.insert(path.join("target/target.toml")),
                "duplicate stage {}",
                path.display()
            );
            selected.push((path, model.clone()));
        }
    }
    for (dir, expected) in inventory {
        check_inventory(&dir, &expected)?;
    }
    Ok(selected)
}

fn entry(root: &Path, path: &Path, model: &str, roots: &mut Vec<PathBuf>) -> Result<PathBuf> {
    let fixture = root.join("examples/benchmarks");
    let shared = fixture.join("agibot_speed");
    let class = crate::util::split_path_with_indices(model)
        .last()
        .copied()
        .context("empty model")?;
    let file = format!("{class}.mo");
    match model {
        "BamWalker" => {
            roots.push(path.join("Rumoca"));
            return Ok(fixture.join("microduck_training/first_order").join(file));
        }
        "G1WalkingTask" => return Ok(fixture.join("unitree_g1").join(file)),
        "HostedPolicyUpdate24" => roots.push(shared.join("HostedPolicyUpdate.mo")),
        "PollenPolicy61" | "PollenPolicy76" => roots.insert(0, shared.join("MjlabPolicy.mo")),
        name if name.ends_with("Rsl501") => {
            roots.insert(
                0,
                shared.join(format!("{}.mo", name.trim_end_matches("Rsl501"))),
            );
        }
        name if name.starts_with("Rumoca.ReinforcementLearning.") => {
            roots.push(path.join("sources"));
            return Ok(path.join("sources").join(file));
        }
        _ => {}
    }
    Ok(if path.join(&file).is_file() {
        path.join(file)
    } else {
        path.join("local").join(file)
    })
}

fn prepare(root: &Path, scratch: &Path, path: PathBuf, model: String) -> Result<Stage> {
    let mut roots = ["Rumoca", "RumPakStd", "Modelica", "ModelicaServices"]
        .into_iter()
        .map(|name| path.join("sources").join(name))
        .filter(|p| p.is_dir())
        .collect::<Vec<_>>();
    let mut source = entry(root, &path, &model, &mut roots)?;
    // Studies predating compact source staging for the standalone Warp operators
    // kept the target but referenced the whole checkout. Use the live builder.
    if !source.exists() && !path.join("local").exists() && roots.is_empty() {
        fs::create_dir(scratch)?;
        let library = resident_sources::stage(&root.join("modelica/Rumoca"), scratch)?;
        let file = root
            .join("examples/benchmarks/agibot_speed")
            .join(format!("{model}.mo"));
        source = resident_sources::local_entry(&file, scratch, Some(&library))?;
        roots.push(library);
    }
    ensure!(
        source.is_file() && roots.iter().all(|p| p.exists()),
        "incomplete sources for {model} in {}",
        path.display()
    );
    Ok(Stage {
        path,
        model,
        source,
        roots,
    })
}

pub(super) fn workloads(
    root: &Path,
    args: &Args,
    scratch: &Path,
) -> Result<BTreeMap<String, Vec<Stage>>> {
    let study = args.study.canonicalize()?;
    let inventory = toml::from_str(INVENTORY)?;
    let mut plan = Plan::new(&robot_study::Args {
        smoke: true,
        scale: Some(args.scale),
        robot: args.robot.clone(),
        method: args.method.clone(),
        ..Default::default()
    })?;
    let evidence = study.join("evidence");
    if evidence.join("manifest.json").is_file() {
        let saved = robot_study::capture::load_manifest(&evidence)?;
        for case in &mut plan.cases {
            if let Some(matched) = saved.plan.cases.iter().find(|c| {
                c.robot == case.robot
                    && c.method == case.method
                    && (c.worlds == 1) == (case.worlds == 1)
                    && c.engines.contains(&Engine::Rumoca)
            }) {
                case.worlds = matched.worlds;
            }
        }
    }
    let mut requests = BTreeMap::new();
    for case in plan
        .cases
        .iter()
        .filter(|c| c.engines.contains(&Engine::Rumoca))
    {
        requests.insert(case.id(), groups(&study, case)?);
    }
    if let (Some(physics), Some(learner)) = (&args.velocity2_physics, &args.velocity2_learner) {
        requests.insert(
            "microduck-velocity2".into(),
            vec![
                (physics.canonicalize()?, "velocity2-physics"),
                (learner.canonicalize()?, "velocity2-learner"),
            ],
        );
    }
    let mut cases = BTreeMap::new();
    for (name, parts) in requests {
        let mut stages = Vec::new();
        for (i, (path, model)) in fixtures(&inventory, parts)?.into_iter().enumerate() {
            stages.push(prepare(
                root,
                &scratch.join(format!("{name}-{i}")),
                path,
                model,
            )?);
        }
        ensure!(!stages.is_empty(), "empty workload {name}");
        cases.insert(name, stages);
    }
    Ok(cases)
}
