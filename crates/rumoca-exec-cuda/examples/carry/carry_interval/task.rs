// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Replay the ordered clip on the native plant. Only reference actions and the
//! initial states are inputs. Compare the final substep, including active loads.
use super::{N, Path, Result, compare_field, field};
use crate::carry::{
    INPUT, floats,
    starts::{launch, upload},
    status,
};
use crate::g1_plant::{Interval, Pool, Rule, Scene};
use rumoca_exec_cuda::{CUdeviceptr, CUmodule, CUstream, CudaDriver};

const SCENE: Scene = Scene::new(true);

fn advance(physics: &Interval<'_>, data: &[f32], rows: CUdeviceptr) -> Result<CUdeviceptr> {
    let mut x = Vec::with_capacity(N * SCENE.input());
    for sample in data.as_chunks::<INPUT>().0 {
        x.extend_from_slice(&sample[..SCENE.input() - 4]);
        x.extend_from_slice(&[1., 0., 0., 0.]);
    }
    let driver = physics.pool.driver();
    driver.copy_h2d(physics.frames[0].x, &x)?;
    let mut ops = Vec::new();
    physics.append_step(&mut ops, Rule::Exact, true, None)?;
    physics.append_box_loads(&mut ops, rows, None)?;
    let graph = physics.capture(&ops)?;
    // SAFETY: both pools are live through synchronization, including the last contact rows.
    unsafe { graph.enqueue(CUstream::null())? };
    driver.synchronize()?;
    status(driver, physics.status, N)?;
    Ok(physics.frames.last().ok_or("missing frame")?.z)
}

fn check(
    pool: &Pool<'_>,
    dir: &Path,
    name: &str,
    buffer: CUdeviceptr,
    width: usize,
    tolerance: f64,
) -> Result<bool> {
    let expected = floats(dir, &format!("{name}.f32"), N * width)?;
    let mut values = vec![f32::NAN; N * width];
    pool.driver().copy_d2h(&mut values, buffer)?;
    if let Some(i) = values.iter().position(|x| !x.is_finite()) {
        return Err(format!(
            "non-finite {name} on row {}, column {}",
            i / width,
            i % width
        )
        .into());
    }
    let norm = compare_field(&expected, &values, width, 0..width);
    norm.report(name);
    if norm.max > tolerance {
        let i = norm.row * width + norm.column;
        println!("  reference {}, native {}", expected[i], values[i]);
    }
    if matches!(name, "dr" | "ds") {
        for range in [0..7, 7..36, 36..43, 43..78, 78..84, 84..113, 113..142] {
            compare_field(&expected, &values, width, range.clone()).report(&format!("{range:?}"));
        }
    }
    if name == "obs" {
        for range in [
            0..93,
            93..773,
            773..824,
            824..879,
            879..894,
            894..905,
            905..906,
            906..918,
        ] {
            compare_field(&expected, &values, width, range.clone()).report(&format!("{range:?}"));
        }
    }
    Ok(norm.max <= tolerance)
}

// On a shallow minimum, two rounded distance samples can agree long before
// the corresponding derivatives agree. Keep the raw comparison and also
// compare each engine with the same higher precision distance contribution.
fn independent(pool: &Pool<'_>, dir: &Path, gradient: CUdeviceptr) -> Result<bool> {
    let mut native = vec![f32::NAN; N * 142];
    pool.driver().copy_d2h(&mut native, gradient)?;
    if !native.iter().all(|x| x.is_finite()) {
        return Err("nonfinite observation pullback".into());
    }
    let upstream = floats(dir, "ds.f32", N * 142)?;
    let mut refined = floats(dir, "smooth.f32", N * 142)?;
    let delta = floats(dir, "gap64.f32", N * 43)?;
    for (row, pose) in refined
        .as_chunks_mut::<142>()
        .0
        .iter_mut()
        .zip(delta.as_chunks::<43>().0)
    {
        for (dst, &src) in row.iter_mut().zip(pose) {
            *dst += src;
        }
    }
    let raw = compare_field(&upstream, &native, 142, 0..142);
    raw.report("Independent VJP vs ordered NablaPO");
    if raw.max > 1e-5 {
        println!("Independent binary32 comparison exceeds 1e-5");
    }
    compare_field(&refined, &upstream, 142, 0..142).report("NablaPO vs refined distance VJP");
    let accuracy = compare_field(&refined, &native, 142, 0..142);
    accuracy.report("Rumoca vs refined distance VJP");
    Ok(accuracy.max <= 1e-5)
}

pub(in crate::carry) fn verify(
    driver: &CudaDriver,
    module: CUmodule,
    task: CUmodule,
    dir: &Path,
    replay: &Path,
) -> Result<()> {
    let input = field(replay, "input", N * INPUT)?;
    let data = floats(replay, "data.f32", N * 142)?;
    let mut history = Vec::with_capacity(N * 59);
    for (i, row) in data.as_chunks::<142>().0.iter().enumerate() {
        history.push((i / 4 + 1) as f32);
        history.extend_from_slice(&row[84..]);
    }
    let mut pool = Pool::new(driver, N);
    let motion = upload(&mut pool, &floats(dir, "motion.f32", 657 * 84)?)?;
    let labels = upload(&mut pool, &floats(dir, "labels.f32", 657 * 11)?)?;
    let actions = upload(&mut pool, &history)?;
    let rows = pool.rows(4 * 64 * 5)?;
    let loads = pool.rows(4 * 13)?;
    let flags = pool.rows(4)?;
    let terms = pool.rows(4 * 14)?;
    let gradient = pool.rows(4 * 142)?;
    let physics = Interval::for_scene(driver, module, SCENE, N, 4)?;
    let z = advance(&physics, &input, rows)?;
    launch(&pool, task, "carry_loads", &[rows, loads, flags], false)?;
    status(driver, flags, N)?;
    let forces = check(&pool, replay, "force", loads, 13, 0.)?;
    launch(
        &pool,
        task,
        "carry_score",
        &[z, actions, motion, labels, terms, gradient, flags],
        false,
    )?;
    status(driver, flags, N)?;
    let reward = check(&pool, replay, "values", terms, 14, 1e-6)?;
    let vjp = check(&pool, replay, "dr", gradient, 142, 1e-5)?;
    let goals = upload(&mut pool, &floats(dir, "goal.f32", 657 * 68)?)?;
    let mut weights = floats(replay, "seed.f32", N * 918)?;
    let seed = upload(&mut pool, &weights)?;
    let obs = pool.rows(4 * 918)?;
    let markers = floats(replay, "markers.f32", N * 11)?;
    if !markers.iter().all(|t| (0.0..=1.0).contains(t)) {
        return Err("invalid reference contact coordinate".into());
    }
    let fixed = upload(&mut pool, &markers)?;
    let observe = |selected| -> Result<()> {
        launch(
            &pool,
            task,
            "carry_features",
            &[
                z, actions, motion, labels, goals, loads, seed, selected, obs, gradient, flags,
            ],
            false,
        )?;
        status(driver, flags, N)
    };
    println!("Observations and pullback with independently selected contacts");
    observe(0)?;
    let features = check(&pool, replay, "obs", obs, 918, 1e-5)?;
    let derivatives = independent(&pool, replay, gradient)?;
    println!("Pullback diagnostic with held closest points");
    observe(fixed)?;
    let held = check(&pool, replay, "ds", gradient, 142, 1e-5)?;
    println!("Pullback diagnostic with zero distance seeds");
    for row in weights.as_chunks_mut::<918>().0 {
        row[894..905].fill(0.);
    }
    driver.copy_h2d(seed, &weights)?;
    observe(0)?;
    let smooth = check(&pool, replay, "smooth", gradient, 142, 1e-5)?;
    if !(forces && reward && vjp && features && derivatives && smooth && held) {
        return Err("carry task mismatch".into());
    }
    Ok(())
}
