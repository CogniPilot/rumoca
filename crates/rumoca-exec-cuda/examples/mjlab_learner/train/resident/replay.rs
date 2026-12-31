// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Replay a recorded first rollout through the resident learner.

use super::super::super::verify;
use super::{BATCHES, Config, CudaDriver, Layout, Learner, PathBuf, Result, STEPS};
use std::{fs, path::Path};

fn config(build: PathBuf, weights: PathBuf, cublas_lt: PathBuf) -> Result<Config> {
    let layout = Layout::capture(&weights)?;
    Ok(Config {
        build,
        cublas_lt,
        worlds: verify::worlds(&weights)?.try_into()?,
        weights,
        actor_inputs: layout.actor,
        critic_inputs: layout.critic,
        actions: layout.actions,
        seed: 42,
        offset: 0,
    })
}

fn step_input(root: &Path, network: &str, step: usize, size: usize) -> Result<Vec<f32>> {
    if network == "actor" && step == STEPS {
        verify::load(&root.join("rollout"), "actor_final", size)
    } else {
        verify::load(&root.join(format!("{network}/{step:03}")), "input", size)
    }
}

fn check(learner: &Learner<'_>, root: &Path) -> Result<()> {
    let rollout = root.join("rollout");
    learner.rollout.verify(&rollout)?;
    learner
        .rollout
        .finish(&rollout, &learner.actor.pass, &learner.critic.pass)?;
    for (name, model, final_step) in [
        ("actor", &learner.actor, STEPS + BATCHES - 1),
        ("critic", &learner.critic, STEPS + BATCHES),
    ] {
        let dir = root.join(format!("{name}/{final_step:03}"));
        model.training.audit(&dir, false)?;
        let mut actual = [0u8; 8];
        learner
            .raw
            .driver
            .copy_bytes_d2h(&mut actual, learner.batch.rate.data)?;
        assert_eq!(fs::read(dir.join("lr.bin"))?, actual);
    }
    Ok(())
}

/// Drive the same resident API used by a native environment. The recorded
/// rewards already contain timeout adjustments, so no second bootstrap applies.
pub(crate) fn first_update(
    build: PathBuf,
    weights: PathBuf,
    cublas_lt: PathBuf,
    save: Option<PathBuf>,
) -> Result<()> {
    let config = config(build, weights, cublas_lt)?;
    let root = &config.weights;
    let rollout = root.join("rollout");
    let driver = CudaDriver::new()?;
    let mut learner = Learner::new(&driver, config.clone())?;
    let worlds = config.worlds as usize;
    let actor = |step| step_input(root, "actor", step, worlds * config.actor_inputs as usize);
    let critic = |step| step_input(root, "critic", step, worlds * config.critic_inputs as usize);
    let (a, c) = learner.initial();
    driver.copy_h2d(a, &actor(0)?)?;
    driver.copy_h2d(c, &critic(0)?)?;
    let rewards = verify::load(&rollout, "rewards", worlds * STEPS)?;
    let dones = verify::load(&rollout, "dones", worlds * STEPS)?;
    let flags = vec![0f32; worlds];
    learner.begin()?;
    learner.rollout.audit_permutation()?;
    let (noise, ids) = learner.draws();
    let count = worlds * STEPS * config.actions as usize;
    driver.copy_h2d(noise, &verify::load(&rollout, "noise", count)?)?;
    let permutation = fs::read(rollout.join("permutation.bin"))?;
    assert_eq!(permutation.len(), worlds * STEPS * 4);
    driver.copy_bytes_h2d(ids, &permutation)?;
    learner.rollout.audit_permutation()?;
    for i in 0..STEPS {
        let p = learner.act()?;
        let rows = i * worlds..(i + 1) * worlds;
        driver.copy_h2d(p.actor_next, &actor(i + 1)?)?;
        driver.copy_h2d(p.critic_next, &critic(i + 1)?)?;
        driver.copy_h2d(p.reward, &rewards[rows.clone()])?;
        driver.copy_h2d(p.done, &dones[rows])?;
        driver.copy_h2d(p.timeout, &flags)?;
        learner.process()?;
    }
    println!("Resident PPO {:?}", learner.update()?);
    check(&learner, root)?;
    if let Some(weights) = save {
        learner.save(&weights)?;
        let restored = Learner::new(
            &driver,
            Config {
                weights,
                ..config.clone()
            },
        )?;
        assert_eq!(learner.offset, restored.offset);
        assert_eq!(learner.updates, restored.updates);
        for (name, model, final_step) in [
            ("actor", &restored.actor, STEPS + BATCHES - 1),
            ("critic", &restored.critic, STEPS + BATCHES),
        ] {
            model
                .training
                .audit(&root.join(format!("{name}/{final_step:03}")), false)?;
        }
    }
    Ok(())
}
