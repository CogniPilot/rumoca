// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Isolated upstream checkouts, lock-file verification and the shared HOI clip.

use super::{Context, ENGINE, EVAL, Environment, NABLAPO, Recipe, Robot, SMOKE, hash};
use crate::benchmark_cmd::{Source, checkout, g1_motion, robot_study::native};
use anyhow::{Context as _, Result, ensure};
use std::{
    fs, io,
    path::{Path, PathBuf, absolute},
};

// From scripts/download_omniretarget.sh at NABLAPO. Extract just the study clip.
const ZIP_URL: &str = concat!(
    "https://huggingface.co/datasets/omniretarget/OmniRetarget_Dataset/resolve/",
    "135259130158f1cb1799e4ab9b6566c938285fc9/robot-object.zip"
);
const ZIP_SHA: &str = "93001f298aec587cd2b0a79aa5553d264cf2148e5397d4aa4bb767a9d58041b3";

fn fetch_clip(ctx: &Context, dest: &Path) -> Result<()> {
    ensure!(
        !ctx.offline,
        "offline cache lacks the HOI clip, supply --nabla-clips"
    );
    let dir = tempfile::tempdir_in(dest)?;
    let path = dir.path().join("robot-object.zip");
    ctx.exec(
        ctx.command("curl")
            .args(["-fsSL", "--retry", "3", "--proto", "=https", ZIP_URL, "-o"])
            .arg(&path),
        "nabla-clip.log",
    )?;
    ensure!(hash(&path)? == ZIP_SHA, "unexpected OmniRetarget archive");
    let mut zip = zip::ZipArchive::new(fs::File::open(path)?)?;
    let name = format!("{}.npz", g1_motion::CLIP);
    let item = zip
        .file_names()
        .find(|s| s.rsplit('/').next() == Some(name.as_str()))
        .context("missing HOI clip in robot-object.zip")?
        .to_owned();
    let file = dir.path().join(&name);
    io::copy(&mut zip.by_name(&item)?, &mut fs::File::create(&file)?)?;
    g1_motion::open(dir.path())?;
    fs::rename(file, dest.join(name))?;
    Ok(())
}

pub(super) fn clip(ctx: &Context) -> Result<PathBuf> {
    let dir = match &ctx.nabla.nabla_clips {
        Some(dir) => dir.canonicalize()?,
        None => {
            let dir = ctx.cache.join("nabla/clips");
            fs::create_dir_all(&dir)?;
            if !dir.join(format!("{}.npz", g1_motion::CLIP)).try_exists()? {
                fetch_clip(ctx, &dir)?;
            }
            dir
        }
    };
    g1_motion::open(&dir)?;
    Ok(dir)
}

fn source(ctx: &Context, existing: Option<&Path>, repo: &str, rev: &str) -> Result<PathBuf> {
    let dir = if let Some(dir) = existing {
        dir.canonicalize()?
    } else {
        ctx.cache.join("nabla").join(repo)
    };
    ensure!(
        !ctx.offline || dir.is_dir(),
        "offline cache lacks {repo} at {rev}"
    );
    let parent = dir.parent().context("expected checkout parent")?;
    let name = dir
        .file_name()
        .and_then(|s| s.to_str())
        .context("expected checkout name")?;
    checkout(
        parent,
        name,
        &Source {
            url: format!("https://github.com/sailab-ai/{repo}.git"),
            rev: rev.to_owned(),
        },
    )?;
    Ok(dir)
}

fn cached_interpreter(venv: &Path) -> Result<Option<PathBuf>> {
    let ready = venv.join("ready");
    if !ready.is_file() {
        return Ok(None);
    }
    ensure!(
        fs::read_to_string(ready)? == NABLAPO,
        "the cached environment was installed for another NablaPO revision"
    );
    let python = venv.join("bin/python");
    Ok(python.is_file().then_some(python))
}

fn interpreter(
    ctx: &Context,
    root: &Path,
    po: &Path,
    managed: &Path,
) -> Result<(PathBuf, Option<PathBuf>)> {
    if let Some(python) = &ctx.nabla.nabla_python {
        // Canonicalizing bin/python follows the symlink out of the virtual environment.
        ensure!(python.is_file(), "missing --nabla-python interpreter");
        return Ok((absolute(python)?, None));
    }
    let venv = root.join("venv");
    if let Some(python) = cached_interpreter(&venv)? {
        return Ok((python, None));
    }
    ensure!(
        !ctx.offline,
        "offline cache lacks NablaPO's environment, supply --nabla-python"
    );
    ensure!(
        ctx.nabla.nabla_po.is_none(),
        "use --nabla-python with --nabla-po to keep the supplied checkout unmodified"
    );
    ctx.exec(
        ctx.command("bash")
            .arg(po.join("scripts/setup_env.sh"))
            .arg(&venv)
            .env("MENAGERIE_DIR", managed)
            .env("PYTHON", "python3.12")
            .env_remove("ENGINE_SPEC")
            .env_remove("PYTHONPATH")
            .env("PYTHONNOUSERSITE", "1"),
        "nabla-install.log",
    )?;
    Ok((venv.join("bin/python"), Some(venv.join("ready"))))
}

pub(super) fn environment(ctx: &Context) -> Result<Environment> {
    let root = ctx.cache.join("nabla");
    fs::create_dir_all(&root)?;
    let opt = &ctx.nabla;
    let nvcc = opt
        .nabla_nvcc
        .as_ref()
        .unwrap_or(&ctx.nvcc)
        .canonicalize()?;
    ctx.verify_nvcc(&nvcc, "12.9.86", "nabla-nvcc.txt")
        .context("NablaEngine requires --nabla-nvcc from CUDA 12.9.86")?;
    let checkout = source(ctx, opt.nabla_engine.as_deref(), "NablaEngine", ENGINE)?;
    let po = source(ctx, opt.nabla_po.as_deref(), "NablaPO", NABLAPO)?;
    let managed = root.join("mujoco_menagerie");
    let (python, ready) = interpreter(ctx, &root, &po, &managed)?;
    let menagerie = if let Some(path) = &opt.nabla_menagerie {
        path.canonicalize()?
    } else {
        if !managed.is_dir() {
            ensure!(
                !ctx.offline,
                "supply --nabla-menagerie or populate the cache online"
            );
            ctx.exec(
                ctx.command("bash")
                    .arg(po.join("scripts/setup_menagerie.sh"))
                    .arg(&managed),
                "nabla-menagerie.log",
            )?;
        }
        managed
    };
    let lib_cache = match &opt.nabla_libraries {
        Some(dir) => absolute(dir)?,
        None => root.join("libraries"),
    };
    fs::create_dir_all(&lib_cache)?;
    let script = crate::repo_root()
        .join("examples/benchmarks/unitree_g1/first_order/hoi/reference/environment.py");
    ctx.exec(
        ctx.command(&python)
            .args(["-IB"])
            .arg(script)
            .arg(&po)
            .arg(&menagerie)
            .env("CUDA_VISIBLE_DEVICES", ""),
        "nabla-environment.log",
    )?;
    // Publish a managed installation only after the package, source and asset checks.
    if let Some(marker) = ready {
        let mut temp = tempfile::NamedTempFile::new_in(root.join("venv"))?;
        std::io::Write::write_all(&mut temp, NABLAPO.as_bytes())?;
        temp.persist(marker)?;
    }
    Ok(Environment {
        checkout,
        python,
        lib_cache,
        po,
        data: root,
        menagerie,
        nvcc,
        arch: ctx.machine.arch.clone(),
    })
}

const METADATA: &[&str] = &[
    "DONE",
    "config.json",
    "config.resolved.toml",
    "policy_spec.json",
    "run.jsonl",
    EVAL,
];

// Training metadata belongs to this run, never to the shared dependency cache.
pub(super) fn evaluator_files(
    ctx: &Context,
    robot: Robot,
    source: Option<&Path>,
    env: &Environment,
) -> Result<PathBuf> {
    let label = format!("{}-evaluator", native::carry_label(robot)?);
    let mut entries = METADATA.to_vec();
    if robot == Robot::Agibot {
        entries.push("agibot.json");
    }
    native::artifacts(ctx, &label, &entries, |dir| {
        let probe_dir;
        let run = if let Some(run) = source {
            run.to_owned()
        } else {
            probe_dir = tempfile::tempdir_in(&ctx.modules)?;
            let run = probe_dir.path().join("reference");
            let probe = Recipe {
                robot,
                width: 1,
                seed: 0,
                updates: SMOKE,
            };
            ctx.exec(
                &mut env.carry_run(ctx, &run, probe)?,
                "nabla-evaluator-setup.log",
            )?;
            env.provenance(ctx, &run, probe)?;
            run
        };
        for name in &entries {
            fs::copy(run.join(name), dir.join(name))?;
        }
        Ok(())
    })
}

// RunEvaluator reads the resolved task and actor shape. Its nominal protocol
// fixes 256 lanes and reset seed 1 independently of the trainer width and RNG.
pub(super) fn evaluator(
    ctx: &Context,
    env: &Environment,
    robot: Robot,
) -> Result<(PathBuf, Recipe)> {
    let reference = evaluator_files(ctx, robot, None, env)?;
    let config: serde_json::Value =
        serde_json::from_slice(&fs::read(reference.join("config.json"))?)?;
    let field = |name: &str| -> Result<u32> {
        let v = config["values"][name]
            .as_u64()
            .context("missing evaluator metadata")?;
        Ok(v.try_into()?)
    };
    let recipe = Recipe {
        robot,
        width: field("learner.num_envs")?,
        seed: field("run.seed")?,
        updates: field("run.updates")?,
    };
    Ok((reference, recipe))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn incomplete_nabla_install_is_not_a_cache_hit() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let venv = dir.path();
        fs::create_dir(venv.join("bin"))?;
        let python = venv.join("bin/python");
        fs::write(&python, b"interpreter")?;
        assert!(cached_interpreter(venv)?.is_none());
        fs::write(venv.join("ready"), "other revision")?;
        assert!(cached_interpreter(venv).is_err());
        fs::write(venv.join("ready"), NABLAPO)?;
        assert_eq!(cached_interpreter(venv)?.as_ref(), Some(&python));
        fs::remove_file(python)?;
        assert!(cached_interpreter(venv)?.is_none());
        Ok(())
    }
}
