// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Check the host plan against the deployment before launching it. A headless
//! GPU batch can run each independent trajectory in one warp. Recording keeps
//! per-decision boundaries for preview frames.
#![allow(unsafe_code)]

use crate::{
    Result, Run,
    preview::Preview,
    runtime::{self, Device, Input, JOINTS, OBS, Output},
};
use libloading::Library;
use rumoca_exec_cuda::{CUdeviceptr, CUfunction, CUstream, CudaDriver};
use std::{path::Path, ptr, time::Instant};

pub(super) const HORIZON: usize = 8;
pub(super) const EPOCHS: usize = 8;
pub(super) const TRACE: usize = 2 * OBS + 3 * JOINTS + 6;
pub(super) const REPORT: usize = 7;
pub(super) const HIDDEN: usize = 64;
const fn size(out: usize) -> usize {
    (OBS + 1) * HIDDEN + (HIDDEN + 1) * (HIDDEN + out)
}
pub(super) const MODEL: usize = size(JOINTS) + size(1) + 2 * OBS + 1;
const FIELDS: usize = 18;
const MAX_STEPS: usize = 128;
const INIT: i32 = 0;
const PREPARE: i32 = 1;
const CLOSE: i32 = 4;
const LOAD: i32 = 5;
const FOLD: i32 = 6;
const SCALE: i32 = 7;
const WINDOW: i32 = 17;
const WINDOW_STEPS: usize = 6 * HORIZON;
const WINDOW_LAYOUT: i32 = 3;
const TRACE_OUTPUT: i32 = 16;

pub(super) enum Training {
    Standard,
    Replay,
    Record,
}

#[derive(Copy, Clone, Default, Eq, PartialEq)]
#[repr(C)]
struct Step {
    op: i32,
    index: i32,
    lanes: i32,
}

#[derive(Copy, Clone)]
#[repr(C)]
struct Frame {
    worlds: i32,
    update: i32,
    seed: u32,
    replay: i32,
    step: Step,
}

type Context = [CUdeviceptr; 7];
type Build = unsafe extern "C" fn(i32, *mut i32, i32, *mut Step, i32) -> i32;
type Cpu = unsafe extern "C" fn(i32, i32, u32, i32, *mut f32, i32) -> i32;

struct Plan {
    image: Library,
    info: [i32; FIELDS],
    schedule: Vec<Step>,
    frame: Frame,
    updates: i32,
}

// A reverse call must consume the same update's accepted tick ledger exactly
// once. Reject a stale or partial host plan before loading its paired device.
fn check_history(schedule: &[Step], worlds: i32) -> Result<()> {
    let mut next = 0;
    let mut remaining = HORIZON as i32;
    for s in schedule {
        if s.lanes < 1
            || s.index < 0
            || s.index > EPOCHS as i32
            || !(INIT..=TRACE_OUTPUT).contains(&s.op)
        {
            return Err("invalid learner schedule".into());
        }
        if s.op == runtime::Mode::Forward as i32 {
            if s.index != next || s.lanes != worlds || next >= HORIZON as i32 {
                return Err("invalid forward trajectory".into());
            }
            next += 1;
        } else if s.op == runtime::Mode::Pullback as i32 {
            remaining -= 1;
            if next != HORIZON as i32 || s.index != remaining || s.lanes != worlds {
                return Err("unpaired pullback".into());
            }
        }
    }
    if remaining != 0 {
        return Err("incomplete pullback".into());
    }
    Ok(())
}

// Only the consecutive forward and reverse sweeps are world-local.
// Keep sampling, reductions and optimizer calls in the host's exact order.
fn collapse_window(schedule: &mut Vec<Step>, worlds: i32) -> Result<()> {
    let lanes = worlds
        .checked_mul(runtime::WARP as i32)
        .ok_or("lane overflow")?;
    let init = Step {
        op: INIT,
        index: 0,
        lanes: size(JOINTS) as i32,
    };
    let scale = Step {
        op: SCALE,
        index: 0,
        lanes: runtime::WARP as i32,
    };
    if worlds < 1
        || schedule.first() != Some(&init)
        || schedule.get(WINDOW_STEPS + 1) != Some(&scale)
        || schedule[WINDOW_STEPS + 1..].iter().any(|s| s.op <= FOLD)
    {
        return Err("invalid fused trajectory".into());
    }
    let (steps, _) = schedule[1..=WINDOW_STEPS].as_chunks::<3>();
    for (i, group) in steps.iter().enumerate() {
        let (before, solve, after, index) = if i < HORIZON {
            (PREPARE, runtime::Mode::Forward, CLOSE, i)
        } else {
            (LOAD, runtime::Mode::Pullback, FOLD, 2 * HORIZON - i - 1)
        };
        let step = |op, lanes| Step {
            op,
            index: index as i32,
            lanes,
        };
        if *group
            != [
                step(before, lanes),
                step(solve as i32, worlds),
                step(after, lanes),
            ]
        {
            return Err("unexpected world-local launch".into());
        }
    }
    let fused = Step {
        op: WINDOW,
        index: 0,
        lanes: worlds,
    };
    schedule.splice(1..=WINDOW_STEPS, [fused]);
    Ok(())
}

impl Plan {
    fn new(bundle: &Path, worlds: usize, steps: usize, seed: u32, replay: bool) -> Result<Self> {
        let worlds = i32::try_from(worlds)?;
        let updates = i32::try_from(steps)?;
        if worlds < 1
            || updates < 1
            || updates > i32::MAX / EPOCHS as i32
            || (replay && updates != 1)
        {
            return Err("invalid first-order batch, update count, or replay extent".into());
        }
        let mut info = [0; FIELDS];
        let mut schedule = vec![Step::default(); MAX_STEPS];
        // SAFETY: the trusted paired host deployment receives the exact
        // writable capacities and only exports fixed-layout i32 records.
        let (image, count) = unsafe {
            let image = Library::new(bundle.join("walk.so"))?;
            let build = image.get::<Build>(b"training_plan")?;
            let count = build(
                worlds,
                info.as_mut_ptr(),
                FIELDS as i32,
                schedule.as_mut_ptr(),
                MAX_STEPS as i32,
            );
            (image, usize::try_from(count)?)
        };
        if count == 0
            || count > MAX_STEPS
            || info.iter().any(|&x| x <= 0)
            || !matches!(info[0], 2 | WINDOW_LAYOUT)
            || info[16] != count as i32
            || info[17] != runtime::WARP as i32
            || info[1] != size_of::<Context>() as i32
            || info[2] != size_of::<Frame>() as i32
            || info[7..16]
                != [
                    size_of::<Input>(),
                    size_of::<Output>(),
                    MODEL,
                    REPORT,
                    TRACE,
                    HORIZON,
                    EPOCHS,
                    size(JOINTS),
                    size(1),
                ]
                .map(|x| x as i32)
        {
            return Err("invalid host learner geometry".into());
        }
        schedule.truncate(count);
        check_history(&schedule, worlds)?;
        let frame = Frame {
            worlds,
            update: 0,
            seed,
            replay: i32::from(replay),
            step: Step::default(),
        };
        Ok(Self {
            image,
            info,
            schedule,
            frame,
            updates,
        })
    }

    fn cpu(&self, io: &mut [f32]) -> Result<f64> {
        let f = self.frame;
        let len = i32::try_from(io.len())?;
        let started = Instant::now();
        // SAFETY: host_train checks the common wire format before accessing io.
        let code = unsafe {
            self.image.get::<Cpu>(b"host_train")?(
                f.worlds,
                self.updates,
                f.seed,
                f.replay,
                io.as_mut_ptr(),
                len,
            )
        };
        if code != 0 {
            return Err(format!("host training failed at operator {code}").into());
        }
        Ok(started.elapsed().as_secs_f64())
    }
}

struct DeviceProgram {
    driver: CudaDriver,
    walk: CUfunction,
    window: Option<CUfunction>,
    stage: CUfunction,
    context: Context,
}

impl DeviceProgram {
    fn new(bundle: &Path, plan: &Plan, io: &[f32]) -> Result<Self> {
        let driver = CudaDriver::new()?;
        let module = driver.load_cubin(&bundle.join("walk.cubin"))?;
        let (addr, bytes) = driver.module_global(module, "training_layout")?;
        let mut abi = [0u8; FIELDS * 4];
        if bytes != abi.len() {
            return Err("unknown device training layout".into());
        }
        driver.copy_bytes_d2h(&mut abi, addr)?;
        if !abi
            .into_iter()
            .eq(plan.info.into_iter().flat_map(i32::to_ne_bytes))
        {
            return Err("device/host training ABI mismatch".into());
        }
        let n = plan.frame.worlds as usize;
        let mut context = [0; 7];
        for (i, count) in [1, n, n * HORIZON, n * HORIZON, n, n]
            .into_iter()
            .enumerate()
        {
            let bytes = count
                .checked_mul(plan.info[i + 3] as usize)
                .ok_or("overflow in batch layout")?;
            context[i] = driver.alloc_bytes(bytes)?;
        }
        context[6] = driver.alloc::<f32>(io.len())?;
        driver.copy_h2d(context[6], io)?;
        let walk = driver.get_function(module, "train_step")?;
        let stage = driver.get_function(module, "train_stage")?;
        let window = (plan.info[0] == WINDOW_LAYOUT)
            .then(|| driver.get_function(module, "train_window"))
            .transpose()?;
        Ok(Self {
            driver,
            walk,
            window,
            stage,
            context,
        })
    }

    fn launch(&self, mut frame: Frame) -> Result<()> {
        let s = frame.step;
        let mut context = self.context;
        let mut args = [
            context.as_mut_ptr().cast(),
            ptr::from_mut(&mut frame).cast(),
        ];
        let (kernel, grid, block, label) = if s.op == WINDOW {
            (
                self.window.ok_or("missing train_window")?,
                frame.worlds as u32,
                runtime::WARP,
                "train_window",
            )
        } else if s.op == runtime::Mode::Forward as i32 || s.op == runtime::Mode::Pullback as i32 {
            (self.walk, frame.worlds as u32, runtime::WARP, "train_step")
        } else {
            let block = if s.lanes == 1 { 1 } else { 64 };
            (
                self.stage,
                (s.lanes as u32).div_ceil(block),
                block,
                "train_stage",
            )
        };
        // SAFETY: the matched module's exported ABI agrees on each extent
        // and the two by-value records. The driver owns all seven allocations.
        unsafe {
            self.driver.enqueue_kernel(
                kernel,
                [grid, 1, 1],
                [block, 1, 1],
                CUstream::null(),
                &mut args,
                label,
            )?;
        }
        Ok(())
    }

    fn update(&self, plan: &Plan, update: i32, preview: &mut Option<Preview>) -> Result<()> {
        for &step in &plan.schedule {
            if (step.op == INIT && update != 0)
                || (step.op == TRACE_OUTPUT && plan.frame.replay == 0)
            {
                continue;
            }
            self.launch(Frame {
                update,
                step,
                ..plan.frame
            })?;
            if step.op == CLOSE
                && let Some(view) = preview
            {
                view.capture(&self.driver, self.context[1], step.index)?;
            }
        }

        Ok(())
    }
    fn progress(&self, update: i32, io: &mut [f32]) -> Result<()> {
        self.driver.copy_d2h(&mut io[..REPORT], self.context[6])?;
        if io[0] != 0. || !io[..REPORT].iter().all(|x| x.is_finite()) {
            return Err(format!(
                "GPU learner failure at update {}: {:?}",
                update + 1,
                &io[..REPORT]
            )
            .into());
        }
        println!(
            "update {} reward {:.6} actor {:.6} critic {:.6} falls {}",
            update + 1,
            io[1],
            io[4],
            io[5],
            io[2]
        );
        Ok(())
    }
    fn run(
        &self,
        plan: &Plan,
        io: &mut [f32],
        setup: Instant,
        mut preview: Option<Preview>,
        mut save: impl FnMut(usize, &[f32]) -> Result<()>,
    ) -> Result<Timing> {
        let setup_s = setup.elapsed().as_secs_f64();
        let started = Instant::now();
        let mut first_update_s = None;
        let mut first_mean_reward = None;
        let mut warm_update_ns = Vec::new();
        let mut previous = None;
        // The reference starts the clock before saving its initial actor.
        save(0, &io[..MODEL])?;
        for update in 0..plan.updates {
            self.update(plan, update, &mut preview)?;
            let report = preview.is_some()
                || update == 0
                || (update + 1) % 10 == 0
                || update + 1 == plan.updates;
            if report {
                self.progress(update, io)?;
            }
            if let Some(view) = &mut preview {
                view.publish(started.elapsed().as_secs_f32(), io[1], io[2])?;
            }
            let done = update + 1;
            if done == plan.updates || done % 100 == 0 {
                self.driver.copy_d2h(io, self.context[6])?;
                save(done as usize, &io[REPORT..REPORT + MODEL])?;
            }
            // Observe only existing synchronized boundaries. A headless run
            // reports the mean per update in each block between progress reads.
            if !report || warm_update_ns.len() >= 64 {
                continue;
            }
            let now = started.elapsed();
            if let Some((last, end)) = previous {
                let nanos = now.saturating_sub(end).as_nanos() / (done - last) as u128;
                warm_update_ns.push(u64::try_from(nanos)?);
            } else {
                first_update_s = Some(now.as_secs_f64());
                first_mean_reward = Some(io[1]);
            }
            previous = Some((done, now));
        }
        Ok(Timing {
            setup_s,
            elapsed_s: started.elapsed().as_secs_f64(),
            first_update_s,
            first_mean_reward,
            warm_update_ns,
        })
    }
}

pub(super) struct Timing {
    pub setup_s: f64,
    pub elapsed_s: f64,
    pub first_update_s: Option<f64>,
    pub first_mean_reward: Option<f32>,
    pub warm_update_ns: Vec<u64>,
}

pub(super) fn execute(
    run: &Run,
    n: usize,
    updates: usize,
    seed: u32,
    mode: Training,
    io: &mut Vec<f32>,
    mut save: impl FnMut(usize, &[f32]) -> Result<()>,
) -> Result<Timing> {
    let replay = matches!(mode, Training::Replay);
    let bundle = &run.bundle;
    let setup = Instant::now();
    let mut plan = Plan::new(bundle, n, updates, seed, replay)?;
    let draws = if replay {
        n * HORIZON * (JOINTS + EPOCHS + 1)
    } else {
        0
    };
    if io.len() != MODEL + n + draws {
        return Err("bad learner input width".into());
    }
    let details = if replay { n * HORIZON * TRACE } else { 0 };
    io.resize(REPORT + MODEL + n + details, 0.);
    let elapsed = match run.device {
        Device::Cpu => {
            let setup_s = setup.elapsed().as_secs_f64();
            let elapsed_s = plan.cpu(io)?;
            save(updates, &io[REPORT..REPORT + MODEL])?;
            Timing {
                setup_s,
                elapsed_s,
                first_update_s: None,
                first_mean_reward: None,
                warm_update_ns: Vec::new(),
            }
        }
        Device::Cuda => {
            let view = matches!(mode, Training::Record)
                .then(|| Preview::new(&run.out, n, updates, plan.info[4]))
                .transpose()?;
            if view.is_none() && plan.info[0] == WINDOW_LAYOUT {
                collapse_window(&mut plan.schedule, plan.frame.worlds)?;
            }
            DeviceProgram::new(bundle, &plan, io)?.run(&plan, io, setup, view, save)?
        }
    };
    if io[0] != 0. || io[6] != updates as f32 || !io.iter().all(|v| v.is_finite()) {
        return Err("invalid learner report".into());
    }
    Ok(elapsed)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn replay_uses_each_accepted_trajectory_once_in_reverse_order() {
        let call = |op: runtime::Mode, index| Step {
            op: op as i32,
            index,
            lanes: 7,
        };
        let mut calls = (0..HORIZON as i32)
            .map(|i| call(runtime::Mode::Forward, i))
            .chain(
                (0..HORIZON as i32)
                    .rev()
                    .map(|i| call(runtime::Mode::Pullback, i)),
            )
            .collect::<Vec<_>>();
        assert!(check_history(&calls, 7).is_ok());
        assert!(check_history(&calls[1..], 7).is_err());
        assert!(check_history(&calls[..calls.len() - 1], 7).is_err());
        assert!(check_history(&calls, 8).is_err());
        calls.swap(HORIZON, HORIZON + 1);
        assert!(check_history(&calls, 7).is_err());
        calls[HORIZON] = calls[HORIZON + 1];
        assert!(check_history(&calls, 7).is_err());
    }

    #[test]
    fn fusion_requires_a_complete_uninterrupted_window() {
        let worlds = 7;
        let init = Step {
            op: INIT,
            index: 0,
            lanes: size(JOINTS) as i32,
        };
        let mut calls = vec![init];
        let lanes = worlds * runtime::WARP as i32;
        let mut append = |[before, solve, after]: [i32; 3], index| {
            calls.extend([
                Step {
                    op: before,
                    index,
                    lanes,
                },
                Step {
                    op: solve,
                    index,
                    lanes: worlds,
                },
                Step {
                    op: after,
                    index,
                    lanes,
                },
            ]);
        };
        for t in 0..HORIZON as i32 {
            append([1, 2, 4], t);
        }
        for t in (0..HORIZON as i32).rev() {
            append([5, 3, 6], t);
        }
        let cross_world = Step {
            op: 7,
            index: 0,
            lanes: runtime::WARP as i32,
        };
        calls.push(cross_world);
        for i in 0..calls.len() {
            assert!(collapse_window(&mut calls[..i].to_vec(), worlds).is_err());
            let mut broken = calls.clone();
            broken[i].lanes += 1;
            assert!(collapse_window(&mut broken, worlds).is_err());
            broken[i] = calls[i];
            broken[i].index += 1;
            assert!(collapse_window(&mut broken, worlds).is_err());
            broken[i] = calls[i];
            broken.swap(i, (i + 1) % calls.len());
            assert!(collapse_window(&mut broken, worlds).is_err());
        }
        calls.push(calls[1]);
        assert!(collapse_window(&mut calls, worlds).is_err());
        calls.pop();
        collapse_window(&mut calls, worlds).unwrap();
        assert!(
            calls
                == [
                    init,
                    Step {
                        op: WINDOW,
                        index: 0,
                        lanes: worlds
                    },
                    cross_world
                ]
        );
    }
}
