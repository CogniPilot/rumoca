// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Once per reference clip, screen the candidate starts with four 5 ms probe steps.
//! A successful probe makes the original frame eligible. Never use its settled state.

use super::{
    Arg, CUdeviceptr, CUmodule, CUstream, CudaDriver, CudaKernelStage, Path, Result, SLOTS, floats,
    fs, status,
};
use crate::g1_plant::{Interval, Pool, Rule, Scene};
use std::ffi::OsString;

const SCENE: Scene = Scene::new(true);
const FRAMES: usize = 657;
const ROW: usize = 52;
const WARM: usize = SCENE.state() + SCENE.velocity();
const CONTROL: usize = SCENE.input() - 4;

pub(super) fn upload(pool: &mut Pool<'_>, data: &[f32]) -> Result<CUdeviceptr> {
    let storage = pool.bytes(size_of_val(data))?;
    pool.driver().copy_h2d(storage, data)?;
    Ok(storage)
}

const CHANNELS: usize = 11;
const LABEL_UNION: &str = "carry_label_union";

fn label_union(labels: &[f32]) -> Result<u32> {
    if labels.len() != FRAMES * CHANNELS {
        return Err("expected the complete reference label table".into());
    }
    let mut mask = 0;
    for (i, &flag) in labels.iter().enumerate() {
        match flag {
            0.0 => (),
            1.0 => mask |= 1 << (i % CHANNELS),
            _ => return Err(format!("invalid contact label at index {i}").into()),
        }
    }
    Ok(mask)
}

// A fresh module starts unbound. Never change a library already bound to
// graphs, and only permit legacy modules with their original G1 channels.
fn needs_binding(current: Option<u32>, mask: u32) -> Result<bool> {
    match current {
        Some(u32::MAX) => Ok(true),
        Some(bound) if bound == mask => Ok(false),
        None if mask == 0x1ff => Ok(false),
        _ => Err("carry task and reference contact masks differ, rebuild the task module".into()),
    }
}

pub(super) fn upload_labels(
    pool: &mut Pool<'_>,
    task: CUmodule,
    dir: &Path,
) -> Result<CUdeviceptr> {
    let labels = floats(dir, "labels.f32", FRAMES * CHANNELS)?;
    let mask = label_union(&labels)?;
    let driver = pool.driver();
    if needs_binding(driver.optional_global_u32(task, LABEL_UNION)?, mask)? {
        let (address, _) = driver.module_global(task, LABEL_UNION)?;
        driver.copy_bytes_h2d(address, &mask.to_le_bytes())?;
        if driver.optional_global_u32(task, LABEL_UNION)? != Some(mask) {
            return Err("failed to bind carry contact labels".into());
        }
    }
    upload(pool, &labels)
}

pub(super) fn launch(
    pool: &Pool<'_>,
    module: CUmodule,
    kernel: &str,
    addresses: &[CUdeviceptr],
    per_warp: bool,
) -> Result<()> {
    let driver = pool.driver();
    let n = u32::try_from(pool.worlds())?;
    let mut args: Vec<_> = addresses.iter().copied().map(Arg::Address).collect();
    if !per_warp {
        args.push(Arg::Unsigned(n));
    }
    let stage = CudaKernelStage {
        function: driver.get_function(module, kernel)?,
        grid: [if per_warp { n } else { n.div_ceil(32) }, 1, 1],
        block: [32, 1, 1],
        shared_bytes: 0,
        arguments: &args,
        predecessors: &[],
    };
    // SAFETY: the caller allocates full rows in the pool for every lane. The
    // interval and pool are held until the launch has completed.
    let graph = unsafe { driver.build_kernel_graph(&[stage])? };
    unsafe { graph.enqueue(CUstream::null())? };
    driver.synchronize()?;
    Ok(())
}

fn reference(driver: &CudaDriver, task: CUmodule, motion: &[f32], dir: &Path) -> Result<Vec<f32>> {
    let mut pool = Pool::new(driver, FRAMES);
    let x = upload(&mut pool, motion)?;
    let output = pool.rows(4 * ROW)?;
    let flags = pool.rows(4)?;
    let goals = pool.rows(4 * 68)?;
    launch(
        &pool,
        task,
        "carry_reference",
        &[x, output, goals, flags],
        false,
    )?;
    status(driver, flags, FRAMES)?;
    let mut data = vec![f32::NAN; FRAMES * 68];
    driver.copy_d2h(&mut data, goals)?;
    if !data.iter().all(|x| x.is_finite()) {
        return Err("nonfinite reference goal".into());
    }
    let bytes: Vec<_> = data.iter().flat_map(|x| x.to_le_bytes()).collect();
    fs::write(dir.join("goal.f32"), bytes)?;
    let mut features = vec![f32::NAN; FRAMES * ROW];
    driver.copy_d2h(&mut features, output)?;
    if !features.iter().all(|x| x.is_finite()) {
        return Err("nonfinite reference features".into());
    }
    Ok(features)
}

fn witness(pool: &mut Pool<'_>, module: CUmodule, initial: &[f32]) -> Result<CUdeviceptr> {
    let mut project = |range: std::ops::Range<usize>| {
        let data: Vec<_> = initial
            .as_chunks::<{ SCENE.input() }>()
            .0
            .iter()
            .flat_map(|x| x[range.clone()].iter().copied())
            .collect();
        upload(pool, &data)
    };
    let q = project(0..SCENE.position())?;
    let v = project(SCENE.position()..SCENE.state())?;
    let u = project(WARM..CONTROL)?;
    let poses = pool.rows(4 * 10)?;
    let contacts = pool.rows(4 * SLOTS * 14)?;
    launch(
        pool,
        module,
        "box_witnesses",
        &[q, v, u, poses, contacts],
        true,
    )?;
    let mut check = vec![f32::NAN; 10 * pool.worlds()];
    pool.driver().copy_d2h(&mut check, poses)?;
    if !check.iter().all(|x| x.is_finite()) {
        return Err("invalid box poses in reset probe".into());
    }
    Ok(contacts)
}

fn advance_robot(input: &mut [f32], output: &[f32]) {
    let robot = Scene::ROBOT;
    let rate = SCENE.position()..SCENE.position() + robot.velocity();
    input[..robot.position()].copy_from_slice(&output[..robot.position()]);
    input[rate.clone()].copy_from_slice(&output[rate]);
    input[SCENE.state()..WARM].copy_from_slice(&output[SCENE.state()..WARM]);
}

fn probe(driver: &CudaDriver, module: CUmodule, task: CUmodule, x: &mut [f32]) -> Result<Vec<f32>> {
    let n = x.len() / SCENE.input();
    let mut pool = Pool::new(driver, n);
    let original: Vec<_> = x
        .as_chunks::<{ SCENE.input() }>()
        .0
        .iter()
        .flat_map(|r| r[43..78].iter().copied())
        .collect();
    let rates = upload(&mut pool, &original)?;
    let physics = Interval::for_scene(driver, module, SCENE, n, 1)?;
    let mut ops = Vec::new();
    physics.append_step(&mut ops, Rule::Exact, true, None)?;
    let graph = physics.capture(&ops)?;
    let frame = physics.frames[0];
    let mut last = vec![f32::NAN; n * SCENE.output()];
    for tick in 0..4 {
        driver.copy_h2d(frame.x, x)?;
        // SAFETY: all captured allocations belong to physics through synchronization.
        unsafe { graph.enqueue(CUstream::null())? };
        driver.synchronize()?;
        status(driver, physics.status, n)?;
        driver.copy_d2h(&mut last, frame.z)?;
        for (input, output) in x
            .as_chunks_mut::<{ SCENE.input() }>()
            .0
            .iter_mut()
            .zip(last.as_chunks::<{ SCENE.output() }>().0)
        {
            if !output[..WARM].iter().all(|x| x.is_finite()) {
                return Err("nonfinite probe state".into());
            }
            if tick < 3 {
                advance_robot(input, output);
            }
        }
    }
    // The reported contacts were assembled before integration of the last tick.
    let contacts = witness(&mut pool, module, x)?;
    let result = pool.rows(3 * 4)?;
    let flags = pool.rows(4)?;
    launch(
        &pool,
        task,
        "carry_admit",
        &[rates, frame.z, contacts, result, flags],
        false,
    )?;
    status(driver, flags, n)?;
    let mut rows = vec![f32::NAN; 3 * n];
    driver.copy_d2h(&mut rows, result)?;
    Ok(rows)
}

fn select(
    driver: &CudaDriver,
    module: CUmodule,
    task: CUmodule,
    motion: &[f32],
    features: &[f32],
) -> Result<Vec<u8>> {
    let mut valid = vec![0_u8; FRAMES];
    let mut indices = Vec::new();
    let mut x = Vec::new();
    for (i, row) in features
        .as_chunks::<ROW>()
        .0
        .iter()
        .take(FRAMES - 2)
        .enumerate()
    {
        match row[22] {
            0.0 => continue,
            1.0 => valid[i] = 1,
            2.0 => {
                indices.push(i);
                let mut sample = [0.; SCENE.input()];
                sample[..SCENE.state()]
                    .copy_from_slice(&motion[i * SCENE.state()..(i + 1) * SCENE.state()]);
                sample[WARM..CONTROL].copy_from_slice(&row[23..]);
                sample[CONTROL] = 1.;
                x.extend(sample);
            }
            _ => return Err("invalid start category".into()),
        }
    }
    let clear = valid.iter().filter(|&&b| b == 1).count();
    let mut settled = 0;
    if !indices.is_empty() {
        let probes = probe(driver, module, task, &mut x)?;
        for (&index, row) in indices.iter().zip(probes.as_chunks::<3>().0) {
            if !row.iter().all(|x| x.is_finite()) || !matches!(row[2], 0.0 | 1.0) {
                return Err("invalid reset result".into());
            }
            if row[2] == 1.0 {
                valid[index] = 1;
                settled += 1;
            }
        }
    }
    println!(
        "G1 carry clip: {clear} clear, {settled}/{} settled, {} eligible starts",
        indices.len(),
        clear + settled
    );
    Ok(valid)
}

pub(crate) fn run(
    driver: &CudaDriver,
    module: CUmodule,
    mut args: impl Iterator<Item = OsString>,
) -> Result<()> {
    let task = args.next().ok_or("missing carry task cubin")?;
    let output = args.next().ok_or("missing clip directory")?;
    let dir = Path::new(&output);
    let motion = floats(dir, "motion.f32", FRAMES * SCENE.state())?;
    let task = driver.load_cubin(Path::new(&task))?;
    let features = reference(driver, task, &motion, dir)?;
    let labels: Vec<_> = features
        .as_chunks::<ROW>()
        .0
        .iter()
        .flat_map(|row| row[11..22].iter().flat_map(|x| x.to_le_bytes()))
        .collect();
    fs::write(dir.join("labels.f32"), labels)?;
    let valid = select(driver, module, task, &motion, &features)?;
    fs::write(dir.join("valid.u8"), valid)?;
    if let Some(replay) = args.next() {
        super::carry_interval::task::verify(driver, module, task, dir, Path::new(&replay))?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn labels_include_the_final_frame_even_when_it_is_not_a_start() -> Result<()> {
        let mut labels = vec![0.; FRAMES * CHANNELS];
        labels[..6].fill(1.);
        assert_eq!(label_union(&labels)?, 0x3f);
        labels[(FRAMES - 1) * CHANNELS + 10] = 1.;
        assert_eq!(label_union(&labels)?, 0x43f);
        assert!(label_union(&labels[..(FRAMES - 1) * CHANNELS]).is_err());
        for bad in [-1., 0.5, f32::NAN] {
            labels[0] = bad;
            assert!(label_union(&labels).is_err());
        }
        Ok(())
    }

    #[test]
    fn only_g1_labels_can_reuse_a_legacy_nine_channel_task() -> Result<()> {
        let mut labels = vec![0.; FRAMES * CHANNELS];
        labels[..9].fill(1.);
        assert!(!needs_binding(None, label_union(&labels)?)?);
        assert!(needs_binding(None, 0x3f).is_err());
        assert!(needs_binding(Some(u32::MAX), 0x3f)?);
        assert!(!needs_binding(Some(0x3f), 0x3f)?);
        assert!(needs_binding(Some(0x1ff), 0x3f).is_err());
        Ok(())
    }

    #[test]
    fn probe_holds_the_load_and_controls_but_advances_both_warm_starts() {
        let original: [f32; SCENE.input()] = std::array::from_fn(|i| i as f32);
        let next: [f32; SCENE.output()] = std::array::from_fn(|i| -(i as f32 + 1.0));
        let mut x = original;
        advance_robot(&mut x, &next);
        for i in 0..x.len() {
            let held = matches!(i, 36..=42 | 78..=83 | 125..);
            assert_eq!(x[i], if held { original[i] } else { next[i] }, "slot {i}");
        }
    }
}
