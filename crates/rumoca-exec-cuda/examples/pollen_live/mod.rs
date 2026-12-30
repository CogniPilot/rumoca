// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! The task supplies commands, randomization, episode resets and BAM. The
//! flat and rough deployments use separate graphs. The shared-physics teacher
//! experiment retains the upstream simulator to isolate the PPO learner.

use crate::{
    Buffers, CudaDriver, CudaGraphStage, PhysicsStages, Result, Trace, c_char, c_void,
    mjlab_learner::{
        STEPS,
        resident::{Config, Learner},
    },
    pollen::{self, collision::SelfContact, sensors::Sensors},
};
use rumoca_exec_cuda::{CUstream, CudaGraph};
use serde_json::{Value, json};
use std::{ffi::CString, path::PathBuf, time::Instant};

pub(crate) type Callback = unsafe extern "C" fn(*mut c_void, *const c_char) -> i32;

#[derive(serde::Deserialize)]
#[serde(untagged, deny_unknown_fields)]
pub(crate) enum Deployment {
    Training(Box<Options>),
    Evaluation {
        evaluation: Box<crate::backlash::Request>,
        decisions: u32,
        worlds: u32,
    },
}

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Options {
    initial: PathBuf,
    resume: Option<PathBuf>,
    physics: Physics,
    learner: PathBuf,
    blas: PathBuf,
    output: PathBuf,
    updates: u32,
    save_interval: u32,
    worlds: u32,
    seed: u32,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "snake_case")]
enum Physics {
    Compiled(PathBuf),
    Velocity2(Box<crate::backlash::Request>),
    Velocity2Warp,
}

pub(crate) struct Plant<'d> {
    step: CudaGraph<'d>,
    forward: CudaGraph<'d>,
    reset: Option<CudaGraph<'d>>,
    calls: u32,
}

impl<'d> Plant<'d> {
    fn velocity2(
        driver: &'d CudaDriver,
        batch: &crate::backlash::Request,
        worlds: u32,
    ) -> Result<Self> {
        let (step, forward) = batch.graphs(driver, Some(worlds))?;
        let forward = forward.ok_or("missing teacher refresh graph")?;
        Ok(Self {
            step,
            forward,
            reset: batch.reset_graph(driver)?,
            calls: 0,
        })
    }

    fn decision(&mut self, callback: Callback, event: &Value) -> Result<()> {
        self.calls = 0;
        notify(callback, std::ptr::from_mut(self).cast(), event)?;
        if self.calls != 5 {
            return Err("incomplete plant step".into());
        }
        Ok(())
    }

    pub(crate) fn tick(&mut self, forward: u32) -> Result<()> {
        let graph = match (self.calls, forward) {
            (0..=3, 0) => &self.step,
            (4, 1) => &self.forward,
            (4, 2) => self.reset.as_ref().ok_or("missing rest-pose graph")?,
            _ => return Err("expected four 5 ms ticks and one sensor refresh per action".into()),
        };
        // SAFETY: graph storage and application buffers outlive the caller's
        // callback. All imports and exports are ordered on this same stream.
        unsafe { graph.enqueue(CUstream::null())? };
        self.calls += u32::from(forward != 2);
        Ok(())
    }
}

// Sensor frames use pre-integration kinematics and recovered constraint
// forces. Split off only the two final writeback stages of the live graph.
fn integrate<'a>(stages: &PhysicsStages<'a>) -> Result<[CudaGraphStage<'a>; 2]> {
    let [
        CudaGraphStage::Kernel(first),
        CudaGraphStage::Kernel(second),
    ] = &stages.integration[stages.forward.len()..]
    else {
        return Err("expected damped solve and position advance".into());
    };
    let (mut damped, mut advance) = (*first, *second);
    if damped.predecessors != [stages.forward.len() - 1]
        || advance.predecessors != [stages.forward.len()]
    {
        return Err("unexpected integration dependencies".into());
    }
    damped.predecessors = &[];
    advance.predecessors = &[0];
    Ok([
        CudaGraphStage::Kernel(damped),
        CudaGraphStage::Kernel(advance),
    ])
}

fn graphs<'d>(
    driver: &'d CudaDriver,
    stages: &PhysicsStages<'_>,
    collision: &SelfContact,
    sensors: &Sensors,
) -> Result<Plant<'d>> {
    let extra = collision.stages();
    let readout = sensors.stages();
    let graph = |tail: &[CudaGraphStage<'_>]| unsafe {
        // The final two kernels use the same allocations as the forward
        // sections. The CUDA graph captures argument values at construction.
        driver.build_graph_sections(&[
            stages.prefix,
            stages.forces,
            &extra,
            stages.forward,
            &readout,
            tail,
        ])
    };
    Ok(Plant {
        step: graph(&integrate(stages)?)?,
        forward: graph(&[])?,
        reset: None,
        calls: 0,
    })
}

fn initialize(b: &Buffers, sensors: &Sensors, learner: &Learner<'_>) -> Value {
    let (actor, critic) = learner.initial();
    json!({
        "event": "bind",
        "actor": actor, "critic": critic,
        "model": {
            "body_mass": b.body_mass, "body_subtreemass": b.body_subtreemass,
            "body_inertia": b.body_inertia, "body_iquat": b.body_iquat,
            "body_ipos": b.body_ipos, "body_invweight0": b.body_invweight0,
            "dof_armature": b.dof_armature, "dof_invweight0": b.dof_invweight0,
            "geom_friction": b.geom_friction,
            "dof_frictionloss": b.actuation.dry, "dof_damping": b.actuation.damping,
        },
        "state": {
            "ctrl": b.actuation.control, "qpos": b.qpos, "qvel": b.velocity,
            "qacc_warmstart": b.warm,
        },
        "output": {
            "xpos": b.xpos, "xquat": b.xquat, "cvel": sensors.cvel,
            "site_xpos": sensors.site_xpos, "site_xmat": sensors.site_xmat,
            "sensordata": sensors.sensordata,
        },
        "row_capacity": b.row_capacity, "smooth": b.smooth, "advanced": b.advanced, "spatial": b.spatial,
    })
}

fn notify(callback: Callback, plant: *mut c_void, event: &Value) -> Result<()> {
    let bytes = CString::new(serde_json::to_vec(event)?)?;
    // SAFETY: event is consumed inline, the opaque handle is restricted to
    // four tick and one refresh submissions within a single callback.
    if unsafe { callback(plant, bytes.as_ptr()) } != 0 {
        return Err("upstream environment callback failed".into());
    }
    Ok(())
}

fn rollout(
    learner: &mut Learner<'_>,
    mut plant: Option<&mut Plant<'_>>,
    callback: Callback,
) -> Result<()> {
    learner.begin()?;
    for i in 0..STEPS {
        let step = learner.act()?;
        let event = json!({
            "event": "act", "index": i, "action": step.action,
            "actor": step.actor_next, "critic": step.critic_next,
            "reward": step.reward, "done": step.done, "timeout": step.timeout,
        });
        if let Some(plant) = plant.as_deref_mut() {
            plant.decision(callback, &event)?;
        } else {
            notify(callback, std::ptr::null_mut(), &event)?;
        }
        learner.process()?;
    }
    Ok(())
}

fn train(
    driver: &CudaDriver,
    options: &Options,
    batch: &Buffers,
    stages: PhysicsStages<'_>,
    collision: &SelfContact,
    callback: Callback,
) -> Result<()> {
    let Physics::Compiled(build) = &options.physics else {
        return Err("expected compiled physics".into());
    };
    let sensors = Sensors::new(driver, &Trace(&options.initial), build, batch, collision)?;
    let plant = graphs(driver, &stages, collision, &sensors)?;
    learn(
        driver,
        options,
        Some(plant),
        callback,
        |learner| initialize(batch, &sensors, learner),
        || pollen::check(driver, batch, &options.output),
    )
}

fn learn(
    driver: &CudaDriver,
    options: &Options,
    mut plant: Option<Plant<'_>>,
    callback: Callback,
    bind: impl FnOnce(&Learner<'_>) -> Value,
    check: impl Fn() -> Result<()>,
) -> Result<()> {
    let (actor_inputs, critic_inputs, actions) = match options.physics {
        Physics::Compiled(_) => (65, 80, 15),
        Physics::Velocity2(_) | Physics::Velocity2Warp => (61, 76, 14),
    };
    let mut learner = Learner::new(
        driver,
        Config {
            build: options.learner.clone(),
            cublas_lt: options.blas.clone(),
            weights: options.resume.as_ref().unwrap_or(&options.initial).clone(),
            worlds: options.worlds,
            actor_inputs,
            critic_inputs,
            actions,
            seed: options.seed,
            offset: 0,
        },
    )?;
    let last = learner.validate_budget(options.updates)?;
    notify(callback, std::ptr::null_mut(), &bind(&learner))?;
    for _ in 0..options.updates {
        let before = Instant::now();
        rollout(&mut learner, plant.as_mut(), callback)?;
        check()?;
        // The status copy and learner update already wait for their CUDA work.
        let boundary = Instant::now();
        let report = learner.update()?;
        let learning = boundary.elapsed().as_secs_f64();
        let collection = boundary.duration_since(before).as_secs_f64();
        // RSL-RL numbers its first completed update zero. The flat native
        // runner's existing save cadence counts completed updates instead.
        let index = match options.physics {
            Physics::Velocity2(_) | Physics::Velocity2Warp => report.update - 1,
            Physics::Compiled(_) => report.update,
        };
        if report.update == last || index.is_multiple_of(options.save_interval) {
            learner.save(&options.output.join(format!("checkpoint-{}", report.update)))?;
        }
        notify(
            callback,
            std::ptr::null_mut(),
            &json!({"event":"report", "report":report,
                "collection_seconds":collection,"learning_seconds":learning}),
        )?;
    }
    Ok(())
}

pub(crate) fn run(driver: &CudaDriver, deployment: Deployment, callback: Callback) -> Result<()> {
    let options = match deployment {
        Deployment::Training(options) => options,
        Deployment::Evaluation {
            evaluation,
            decisions,
            worlds,
        } => {
            if decisions == 0 {
                return Err("expected a positive evaluation horizon".into());
            }
            let mut plant = Plant::velocity2(driver, &evaluation, worlds)?;
            for index in 0..decisions {
                plant.decision(callback, &json!({"event":"evaluate","index":index}))?;
            }
            driver.stream_synchronize(CUstream::null())?;
            return evaluation.check(driver);
        }
    };
    if let Some(checkpoint) = &options.resume
        && !checkpoint.join("learner.json").is_file()
    {
        return Err("expected a completed native checkpoint".into());
    }
    if options.updates == 0 || options.save_interval == 0 {
        return Err("expected positive update and checkpoint intervals".into());
    }
    let bind = |learner: &Learner<'_>| {
        let (actor, critic) = learner.initial();
        json!({"event": "bind", "actor": actor, "critic": critic})
    };
    match &options.physics {
        Physics::Compiled(build) => pollen::with_plant(
            driver,
            build,
            &options.initial,
            options.worlds as usize,
            |batch, stages, contacts| train(driver, &options, batch, stages, contacts, callback),
        ),
        Physics::Velocity2(batch) => {
            let plant = Plant::velocity2(driver, batch, options.worlds)?;
            learn(driver, &options, Some(plant), callback, bind, || {
                batch.check(driver)
            })
        }
        Physics::Velocity2Warp => learn(driver, &options, None, callback, bind, || Ok(())),
    }
}
