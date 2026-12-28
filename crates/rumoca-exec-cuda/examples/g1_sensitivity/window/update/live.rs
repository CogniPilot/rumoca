// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Consecutive on-device learner updates after the independent parity gate.
//! Only initial parameters, model constants and reflection maps survive the reset.
mod audit;
mod replay;
mod report;
mod sampling;

use super::super::{Pass, saved::Recording};
use super::{
    ACTOR_BATCH, ACTOR_STEPS, CRITIC, CUstream, CudaDriver, CudaGraph, EPOCHS, Learner, NU, Policy,
    Pool, Ptr, Result, Window,
};
pub(in crate::g1_sensitivity::window) use replay::Layout as ReplayLayout;
use replay::Replay;
use report::Log;
use rumoca_exec_cuda::{
    CUmodule, CudaKernelArgument,
    CudaKernelArgument::{Address as A, Unsigned as U},
};
use sampling::Sampler;
use std::{ffi::OsString, fs, path::PathBuf, time::Instant};

const HORIZON: u32 = 64;
const EPISODE: u32 = 187;
const STIMULI: u32 = 83;

pub(crate) struct Request {
    count: u32,
    full_replay: bool,
    seed: u32,
    sampler: PathBuf,
    out: PathBuf,
}

impl Request {
    pub(crate) fn read(mut args: impl Iterator<Item = OsString>) -> Result<Option<Self>> {
        let Some(flag) = args.next() else {
            return Ok(None);
        };
        let count = args
            .next()
            .ok_or("missing live update count")?
            .to_string_lossy()
            .parse()?;
        let seed = args
            .next()
            .ok_or("missing sampler seed")?
            .to_string_lossy()
            .parse()?;
        let sampler = args.next().ok_or("missing GPU sampler")?.into();
        let out = args.next().ok_or("missing training output")?.into();
        let full_replay = match args.next() {
            None => false,
            Some(last) if last == "--full-replay" => true,
            _ => return Err("unexpected training option".into()),
        };
        if flag != "--train" || args.next().is_some() || !(3..=6000).contains(&count) {
            return Err("expected --train UPDATES SEED SAMPLER OUTPUT".into());
        }
        Ok(Some(Self {
            count,
            full_replay,
            seed,
            sampler,
            out,
        }))
    }

    pub(in crate::g1_sensitivity::window) fn run(
        &self,
        w: &mut Window<'_>,
        mut recording: Option<Recording>,
    ) -> Result<()> {
        if w.stages.len() != HORIZON as usize || w.pool.worlds() > 4096 {
            return Err("unsupported learner or shuffle dimensions".into());
        }
        let mut data = Inputs::new(&mut w.pool, self, w.replay_layout)?;
        let p = w.policy.as_ref().ok_or("live training requires policy")?;
        let learner = w.learner.as_ref().ok_or("live training requires learner")?;
        let driver = w.pool.driver();
        let model = Kernel {
            driver,
            module: w.stages[0].module,
        };
        let random = Kernel {
            driver,
            module: driver.load_cubin(&self.sampler)?,
        };
        let collect = w.graph(Pass::Collect)?;
        let window = w.graph(Pass::Learn)?;
        let phases = learner.graphs(w, p, driver, data.controls)?;
        let reset = learner.initial.graph(driver, learner, p)?;
        fs::create_dir(&self.out)?;
        let mut log = Log::new(&self.out, self.seed, data.n)?;
        // The parity update was on frozen inputs. Restore step zero once,
        // before collection, and never reload parameters during training.
        enqueue(&reset)?;
        data.check_replay(&model, w, p, &collect, &window)?;
        data.reset(&random, &model, w)?;
        data.replay.initialize(&model, w)?;
        data.check(driver)?;
        if let Some(trial) = &mut recording {
            trial.observe_memory(driver)?;
        }
        for update in 0..self.count {
            let start = Instant::now();
            data.schedule(&model, learner, update)?;
            for _ in 0..replay::steps(update) {
                data.transition(&random, &model, w, p, Pass::Collect)?;
                enqueue(&collect)?;
                w.status()?;
                p.status(w)?;
                data.replay.push(&model, w)?;
            }
            data.transition(&random, &model, w, p, Pass::Learn)?;
            data.minibatches(&random, learner)?;
            enqueue(&window)?;
            for phase in &phases {
                enqueue(phase)?;
            }
            driver.stream_synchronize(CUstream::null())?;
            data.check(driver)?;
            learner.status(driver)?;
            p.status(w)?;
            w.status()?;
            log.update(start, w, learner, update, data.replay.len())?;
        }
        log.finish(&self.out, w, p, learner)?;
        if let Some(forecast) = &w.update_forecast {
            forecast.write(&self.out, self.seed, log.mean_ns(self.count)?)?;
        }
        if let Some(mut trial) = recording {
            trial.observe_memory(driver)?;
            trial.write(&self.out, w, log.mean_ns(self.count)?)?;
        }
        Ok(())
    }
}

fn enqueue(graph: &CudaGraph<'_>) -> Result<()> {
    // SAFETY: the checked graphs borrow the same window, streams and allocations.
    // Each complete update synchronizes before checking status and reading metrics.
    unsafe {
        graph.enqueue(CUstream::null())?;
    }
    Ok(())
}

struct Kernel<'a> {
    driver: &'a CudaDriver,
    module: CUmodule,
}

impl Kernel<'_> {
    fn launch(
        &self,
        name: &'static str,
        grid: u32,
        block: u32,
        args: &[CudaKernelArgument],
    ) -> Result<()> {
        let kernel = self.driver.get_function(self.module, name)?;
        // SAFETY: all launch sites here use the checked task and shared sampler
        // ABI. The window owns the buffers through the synchronized update.
        unsafe {
            self.driver.enqueue_arguments(
                kernel,
                [grid, 1, 1],
                [block, 1, 1],
                CUstream::null(),
                args,
                name,
            )?;
        }
        Ok(())
    }
}

struct Inputs {
    n: u32,
    rows: u32,
    sampler: Sampler,
    replay: Replay,
    uniform: Ptr,
    selection: Ptr,
    completed: Ptr,
    controls: Ptr,
    error: Ptr,
}

impl Inputs {
    fn new(pool: &mut Pool<'_>, req: &Request, layout: ReplayLayout) -> Result<Self> {
        let n = u32::try_from(pool.worlds())?;
        let rows = n * HORIZON;
        let error = pool.bytes(4)?;
        pool.driver().copy_bytes_h2d(error, &[0; 4])?;
        Ok(Self {
            n,
            rows,
            error,
            sampler: Sampler::new(pool, rows, req.seed)?,
            replay: Replay::new(pool, layout, req.count, req.full_replay)?,
            uniform: pool.rows(4 * EPISODE.max(STIMULI * HORIZON) as usize)?,
            selection: pool.rows(4)?,
            completed: pool.bytes(4)?,
            controls: pool.bytes(8)?,
        })
    }

    fn reset(&mut self, k: &Kernel<'_>, task: &Kernel<'_>, w: &Window<'_>) -> Result<()> {
        self.sampler.uniform(k, self.uniform, self.n * EPISODE)?;
        task.launch(
            "rmc_episode",
            self.n.div_ceil(32),
            32,
            &[A(self.uniform), A(w.reset), A(self.error), U(self.n)],
        )
    }

    fn transition(
        &mut self,
        k: &Kernel<'_>,
        task: &Kernel<'_>,
        w: &Window<'_>,
        p: &Policy,
        pass: Pass,
    ) -> Result<()> {
        let (n, index) = if pass == Pass::Collect {
            (self.n, None)
        } else {
            self.sampler
                .sample(k, self.selection, self.n, self.replay.len())?;
            (self.rows, Some(self.selection))
        };
        self.replay
            .read(task, w, index, self.controls, self.error)?;
        self.reset(k, task, w)?;
        self.sampler.uniform(k, self.uniform, n * STIMULI)?;
        task.launch(
            "rmc_stimuli",
            n.div_ceil(32),
            32,
            &[A(self.uniform), A(w.draws), A(self.error), U(n)],
        )?;
        self.sampler.normal(k, p.noise, n * NU as u32)
    }

    fn schedule(&self, task: &Kernel<'_>, learner: &Learner, update: u32) -> Result<()> {
        let a = &learner.actor.data;
        let c = &learner.critic.data;
        task.driver
            .copy_bytes_h2d(self.completed, &update.to_ne_bytes())?;
        task.launch(
            "rmc_learner_clock",
            1,
            1,
            &[
                A(self.completed),
                A(a.rates),
                A(c.rates),
                A(self.controls),
                A(a.completed),
                A(c.completed),
                A(self.error),
            ],
        )
    }

    fn minibatches(&mut self, k: &Kernel<'_>, learner: &Learner) -> Result<()> {
        self.sampler.sample(
            k,
            learner.actor.data.ids,
            ACTOR_STEPS * ACTOR_BATCH,
            self.rows,
        )?;
        for epoch in 0..EPOCHS {
            let ids = learner.critic.data.ids + 4 * u64::from(epoch * self.rows);
            self.sampler.shuffle(k, ids)?;
        }
        Ok(())
    }

    fn check(&self, driver: &CudaDriver) -> Result<()> {
        let mut bytes = [0; 4];
        driver.copy_bytes_d2h(&mut bytes, self.error)?;
        if bytes != [0; 4] {
            return Err(format!("training input error {}", u32::from_le_bytes(bytes)).into());
        }
        Ok(())
    }
}
