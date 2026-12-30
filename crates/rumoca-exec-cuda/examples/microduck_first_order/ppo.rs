// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Keep policy, moments, state, action tape and gradients on the device.
//! The ∇PO and PPO trainers share the same checked forward control operation.
#![allow(unsafe_code)]

use crate::{
    Result,
    preview::Preview,
    resident::HORIZON,
    runtime::{self, INPUT, JOINTS, Mode, OBS, OUTPUT, Q, STATE},
};
use rumoca_exec_cuda::{CUdeviceptr, CUfunction, CUstream, CudaDriver};
use serde::Deserialize;
use serde_json::json;
use std::{
    fs,
    path::{Path, PathBuf},
    time::Instant,
};

const HIDDEN: usize = 16;
const PARAMETERS: usize = HIDDEN * (OBS + 1) + (JOINTS + 1) * (HIDDEN + 1);
const THREADS: usize = 128;
const EPOCHS: usize = 2;
const TIMEOUT: usize = 250;
const RECORD: usize = OBS + JOINTS + 6;
const WORDS: usize = 7;
const POSE: usize = Q + 1;
const MODEL: usize = 0;
const RESET: usize = 1;
const IN: usize = 2;
const OUT: usize = 3;
const AGE: usize = 4;
const POSES: usize = 5;
const REPORT: usize = 7;

#[derive(clap::Args)]
pub(crate) struct Train {
    #[arg(long)]
    bundle: PathBuf,
    #[arg(long)]
    policy: PathBuf,
    #[arg(long)]
    initial: PathBuf,
    #[arg(long)]
    out: PathBuf,
    #[arg(long)]
    worlds: usize,
    #[arg(long)]
    updates: usize,
    #[arg(long, default_value_t = 42)]
    seed: i32,
    #[arg(long)]
    record_poses: bool,
    /// Load shared actor and value weights. World and optimizer state start fresh.
    #[arg(long, requires = "record_poses")]
    warm_start: Option<PathBuf>,
}

#[derive(Deserialize)]
struct Initial {
    worlds: usize,
    ages: Vec<usize>,
    q0: Vec<f32>,
}

#[derive(Clone, Copy)]
#[repr(usize)]
enum Stage {
    Init,
    Act,
    Accept,
    Returns,
    Moments,
    Partial,
    Reduce,
    Update,
}

const STAGES: [&str; 8] = [
    "ppo_init",
    "ppo_act",
    "ppo_accept",
    "ppo_returns",
    "ppo_moments",
    "ppo_partial",
    "ppo_reduce",
    "ppo_update",
];
type Buffers = [CUdeviceptr; 9];
type Launch = [i32; 8];

struct Program {
    driver: CudaDriver,
    functions: Vec<CUfunction>,
    walk: CUfunction,
    ports: Buffers,
    shape: Launch,
    worlds: usize,
}

fn verify_layout(driver: &CudaDriver, module: rumoca_exec_cuda::CUmodule) -> Result<()> {
    let (addr, bytes) = driver.module_global(module, "ppo_layout")?;
    let layout = [
        HORIZON,
        OBS,
        JOINTS,
        PARAMETERS,
        THREADS,
        RECORD * 4,
        size_of::<Buffers>(),
        size_of::<Launch>(),
    ];
    let mut data = [0; 32];
    if bytes != data.len() {
        return Err("unsupported PPO layout".into());
    }
    driver.copy_bytes_d2h(&mut data, addr)?;
    if !data
        .into_iter()
        .eq(layout.into_iter().flat_map(|v| (v as i32).to_ne_bytes()))
    {
        return Err("PPO image disagrees with rollout layout".into());
    }
    Ok(())
}

impl Program {
    fn open(t: &Train) -> Result<Self> {
        let driver = CudaDriver::new()?;
        let module = driver.load_cubin(&t.policy)?;
        verify_layout(&driver, module)?;
        let functions = STAGES
            .iter()
            .map(|name| driver.get_function(module, name))
            .collect::<std::result::Result<Vec<_>, _>>()?;
        let plant = driver.load_cubin(&t.bundle.join("walk.cubin"))?;
        let walk = driver.get_function(plant, "walk_warp")?;
        let n = t.worlds;
        let shape = [
            n as i32,
            0,
            t.seed,
            INPUT as i32,
            OUTPUT as i32,
            STATE as i32,
            Q as i32,
            TIMEOUT as i32,
        ];
        let mut ports = [0; 9];
        let frames = n * HORIZON;
        let poses = if t.record_poses { frames * POSE } else { 0 };
        let counts = [
            4 * PARAMETERS,
            STATE,
            n * INPUT,
            n * OUTPUT,
            n,
            poses,
            (PARAMETERS + 1) * frames,
            WORDS,
            (frames + n) * RECORD,
        ];
        for (p, count) in ports.iter_mut().zip(counts) {
            if count > 0 {
                *p = driver.alloc::<f32>(count)?;
            }
        }
        Ok(Self {
            driver,
            functions,
            walk,
            ports,
            shape,
            worlds: n,
        })
    }

    fn launch(&self, stage: Stage, step: usize) -> Result<()> {
        let n = self.worlds;
        let blocks = match stage {
            Stage::Init => n.max(2 * PARAMETERS).div_ceil(THREADS),
            Stage::Partial => (n * HORIZON).div_ceil(THREADS),
            Stage::Reduce => PARAMETERS + 1,
            Stage::Moments | Stage::Update => 1,
            _ => n.div_ceil(THREADS),
        };
        let mut shape = self.shape;
        shape[1] = step.try_into()?;
        let mut ports = self.ports;
        let mut args = [ports.as_mut_ptr().cast(), shape.as_mut_ptr().cast()];
        let k = stage as usize;
        // SAFETY: verify_layout checks both by-value arguments. Programs own
        // the matching buffers for all worlds and the stream orders their uses.
        unsafe {
            self.driver.enqueue_kernel(
                self.functions[k],
                [blocks as u32, 1, 1],
                [THREADS as u32, 1, 1],
                CUstream::null(),
                &mut args,
                STAGES[k],
            )?;
        }
        Ok(())
    }

    fn advance(&self, mode: Mode, worlds: usize) -> Result<()> {
        runtime::enqueue_walk(
            &self.driver,
            self.walk,
            mode as i32,
            self.ports[IN],
            self.ports[OUT],
            worlds.try_into()?,
        )
    }

    fn initialize(&self, initial: &Initial) -> Result<Vec<f32>> {
        self.advance(Mode::Initial, 1)?;
        let mut row = vec![0f32; OUTPUT];
        self.driver.copy_d2h(&mut row, self.ports[OUT])?;
        if row[OUTPUT - 1] != 0. || initial.q0.len() != Q || row[..Q] != initial.q0[..] {
            return Err("wrong reset pose for PPO".into());
        }
        self.driver.copy_h2d(self.ports[RESET], &row[..STATE])?;
        let ages: Vec<_> = initial.ages[..self.worlds]
            .iter()
            .map(|&a| a as f32)
            .collect();
        self.driver.copy_h2d(self.ports[AGE], &ages)?;
        self.driver.copy_h2d(self.ports[REPORT], &[0f32; WORDS])?;
        self.launch(Stage::Init, 0)?;
        self.report()?;
        self.weights()
    }

    fn weights(&self) -> Result<Vec<f32>> {
        let mut weights = vec![0f32; PARAMETERS];
        self.driver.copy_d2h(&mut weights, self.ports[MODEL])?;
        if !weights.iter().all(|v| v.is_finite()) {
            return Err("invalid policy weights".into());
        }
        Ok(weights)
    }

    fn report(&self) -> Result<[f32; WORDS]> {
        let mut data = [0f32; WORDS];
        self.driver.copy_d2h(&mut data, self.ports[REPORT])?;
        if data[0] != 0. || !data.iter().all(|v| v.is_finite()) {
            return Err(format!("invalid PPO update {data:?}").into());
        }
        Ok(data)
    }

    fn update(&self, update: usize) -> Result<[f32; WORDS]> {
        for step in 0..=HORIZON {
            self.advance(Mode::Observe, self.worlds)?;
            self.launch(Stage::Act, update * (HORIZON + 1) + step)?;
            if step < HORIZON {
                self.advance(Mode::Forward, self.worlds)?;
                self.launch(Stage::Accept, step)?;
            }
        }
        self.launch(Stage::Returns, 0)?;
        self.launch(Stage::Moments, 0)?;
        for epoch in 0..EPOCHS {
            self.launch(Stage::Partial, 0)?;
            self.launch(Stage::Reduce, 0)?;
            self.launch(Stage::Update, update * EPOCHS + epoch + 1)?;
        }
        self.report()
    }
}

fn load(path: &Path) -> Result<Vec<f32>> {
    let bytes = fs::read(path)?;
    if bytes.len() != PARAMETERS * size_of::<f32>() {
        return Err("wrong PPO checkpoint size".into());
    }
    let values: Vec<_> = bytes
        .as_chunks::<4>()
        .0
        .iter()
        .copied()
        .map(f32::from_le_bytes)
        .collect();
    if !values.iter().all(|v| v.is_finite()) {
        return Err("invalid PPO checkpoint value".into());
    }
    Ok(values)
}

fn save(path: &Path, weights: &[f32]) -> Result<()> {
    let bytes: Vec<_> = weights.iter().flat_map(|v| v.to_le_bytes()).collect();
    let temp = path.with_extension("tmp");
    fs::write(&temp, bytes)?;
    fs::rename(temp, path)?;
    Ok(())
}

fn delta(x: &[f32], y: &[f32]) -> f64 {
    x.iter()
        .zip(y)
        .map(|(a, b)| f64::from(*a - *b).powi(2))
        .sum::<f64>()
        .sqrt()
}

impl Train {
    fn initial(&self) -> Result<Initial> {
        let initial: Initial = serde_json::from_slice(&fs::read(&self.initial)?)?;
        if !(1..=8192).contains(&self.worlds)
            || self.worlds > initial.worlds
            || initial.worlds != initial.ages.len()
            || initial.ages.iter().any(|&n| n >= TIMEOUT)
            || !(1..i32::MAX).contains(&self.seed)
            || !(1..=100000).contains(&self.updates)
        {
            return Err("invalid PPO training inputs".into());
        }
        Ok(initial)
    }

    pub(crate) fn train(&self) -> Result<()> {
        let setup = Instant::now();
        let initial = self.initial()?;
        fs::create_dir_all(&self.out)?;
        let program = Program::open(self)?;
        let mut first = program.initialize(&initial)?;
        if let Some(path) = &self.warm_start {
            first = load(path)?;
            program.driver.copy_h2d(program.ports[MODEL], &first)?;
        }
        let mut preview = self
            .record_poses
            .then(|| Preview::compact(&self.out, self.worlds, self.updates))
            .transpose()?;
        let setup_s = setup.elapsed().as_secs_f64();
        let mut nanos = Vec::with_capacity(self.updates);
        let mut terms = 0;
        let mut trace = Vec::new();
        let start = Instant::now();
        let mut previous = 0;
        for update in 0..self.updates {
            let report = program.update(update)?;
            if let Some(view) = &mut preview {
                view.capture_window(&program.driver, program.ports[POSES], self.worlds)?;
            }
            terms += report[2] as usize;
            trace.push([report[1], report[5], report[6]]);
            println!(
                "update {} reward {} loss {} resets {}",
                update + 1,
                report[1],
                report[5],
                terms
            );
            if let Some(view) = &mut preview {
                view.publish(start.elapsed().as_secs_f32(), report[1], terms as f32)?;
            }
            let step = update + 1;
            if preview.is_some() && (step == 1 || step % 50 == 0) && step != self.updates {
                let folder = self.out.join(format!("ckpt/actor_{step:06}"));
                fs::create_dir_all(&folder)?;
                save(&folder.join("policy.f32"), &program.weights()?)?;
            }
            let now = start.elapsed().as_nanos();
            nanos.push(u64::try_from(now - previous)?);
            previous = now;
        }
        let elapsed_s = start.elapsed().as_secs_f64();
        let last = program.weights()?;
        let split = PARAMETERS - HIDDEN - 1;
        let actor = HIDDEN * (OBS + 1);
        let actor_delta = delta(&first[actor..split], &last[actor..split]);
        let critic_delta = delta(&first[split..], &last[split..]);
        save(&self.out.join("policy.f32"), &last)?;
        let receipt = json!({
            "method":"ppo","warm_start":self.warm_start.is_some(),"recorded_poses":self.record_poses,"worlds":self.worlds,"updates":self.updates,"seed":self.seed,"horizon":HORIZON,
            "epochs":EPOCHS,"setup_s":setup_s,"elapsed_s":elapsed_s,"first_update_s":nanos[0] as f64*1e-9,
            "warm_update_ns":&nanos[1..],"actor_change":actor_delta,"critic_change":critic_delta,
            "terminations":terms,"steps_per_second":(self.worlds*HORIZON*self.updates) as f64/elapsed_s,
            "policy_shape":[OBS,HIDDEN,JOINTS],"reward_loss_gradient_norm_squared":trace
        });
        fs::write(
            self.out.join("result.json"),
            serde_json::to_vec_pretty(&receipt)?,
        )?;
        Ok(())
    }
}
