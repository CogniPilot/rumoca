// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Advance the checked Newton graph from one state. The trajectory is read
//! back only after all substeps, so no witness can correct an intermediate pose.

use crate::{
    CUdeviceptr, CUmodule, CudaGraph, CudaGraphSection, CudaGraphStage, DOFS, LiveSolver, ROWS,
    Result, Routing, Source, SparseBuffers, State, WORD, WORLDS, collision, contact_rows, euler,
    force_transpose, gradient, gradient_scatter, hessian, iteration,
    policy::Controller,
    resident::{MOTORS, QPOS},
    search,
};

use crate::learner::{self, clear, copy, enqueue};
pub(crate) mod transitions;

const COUNT: usize = WORLDS as usize;
const STEPS: usize = 24;

pub(crate) struct Step<'a> {
    state: &'a State,
    contacts: &'a contact_rows::Replay<'a>,
    geometry: &'a collision::Replay,
    controls: CUdeviceptr,
    initial: &'a crate::Initialization<'a>,
    gradient: &'a gradient::Replay,
    scatter: &'a gradient_scatter::Replay,
    transpose: &'a force_transpose::Replay,
    matrix: &'a hessian::Replay,
    factor: &'a search::Replay,
    iteration: iteration::Inputs<'a>,
    delta: &'a mut hessian::incremental::Replay,
}

impl<'a> Step<'a> {
    pub(crate) fn new(
        live: &LiveSolver<'a>,
        module: CUmodule,
        state: &'a State,
        initial: &'a crate::Initialization<'a>,
        gradient: Option<&'a gradient::Replay>,
        matrix: Option<&'a hessian::Replay>,
        delta: Option<&'a mut hessian::incremental::Replay>,
    ) -> Result<Self> {
        let dynamics = live.actuation.ok_or("missing live actuation")?;
        let gradient = gradient.ok_or("missing initial gradient")?;
        Ok(Self {
            state,
            contacts: live.contacts.ok_or("missing live constraints")?,
            geometry: dynamics.collision().ok_or("missing live collision")?,
            controls: dynamics.frames().ok_or("missing live dynamics")?.controls,
            initial,
            gradient,
            scatter: gradient
                .scatter
                .as_ref()
                .ok_or("missing gradient scatter")?,
            transpose: gradient
                .transpose
                .as_ref()
                .ok_or("missing force transpose")?,
            matrix: matrix.ok_or("missing initial Hessian")?,
            factor: live.search.ok_or("missing initial search")?,
            iteration: live.iteration(module)?,
            delta: delta.ok_or("missing incremental Hessian")?,
        })
    }

    fn reset(&self) -> Vec<CudaGraphStage<'static>> {
        let mut reset = Vec::from(self.contacts.clear_addresses());
        reset.extend(self.transpose.reset_stages());
        reset.extend(self.scatter.reset_stages());
        reset.extend(self.matrix.scatter.reset_stages());
        reset.push(clear(self.gradient.outputs()[2], COUNT * WORD));
        reset
    }

    // Seed the same buffers used for every subsequent Newton iteration.
    fn seed(&self, source: &Source<'_>) -> Result<Vec<CudaGraphStage<'static>>> {
        let inputs = &self.iteration;
        let [_, _, _, _, acceleration, mass] = inputs.line.convergence_inputs();
        let [force, state] = inputs.rows.outputs();
        let mut stages = Vec::new();
        for (from, to, width) in [
            (self.state.acceleration, acceleration, DOFS),
            (self.state.mass_acceleration, mass, DOFS),
            (self.state.residual, inputs.line.row_inputs().0, ROWS),
            (self.state.row_force, force, ROWS),
            (self.state.row_state, state, ROWS),
            (
                self.matrix.matrix,
                self.delta.search_inputs()[0],
                hessian::MATRIX,
            ),
        ] {
            stages.push(copy(from, to, COUNT * width * WORD));
        }
        for ((from, to), width) in self
            .gradient
            .outputs()
            .into_iter()
            .zip(inputs.gradient.outputs)
            .zip([DOFS, DOFS, 1])
            .chain(
                self.factor
                    .outputs
                    .into_iter()
                    .zip(inputs.search.outputs)
                    .zip([hessian::MATRIX, DOFS, 1, 1]),
            )
        {
            stages.push(copy(from, to, COUNT * width * WORD));
        }
        let [done, overflow, niter] = inputs.convergence.live_status();
        let scale = source.upload(&[1_f32.to_le_bytes(); COUNT], 0)?;
        let remaining = source.upload(&[WORLDS.to_le_bytes()], 0)?;
        stages.extend([
            copy(scale, inputs.gradient.convergence_inputs()[2], COUNT * WORD),
            copy(remaining, inputs.convergence.remaining_address(), WORD),
            clear(inputs.gradient.unchanged(), COUNT),
            clear(done, COUNT),
            clear(overflow, COUNT * WORD),
            clear(niter, COUNT * WORD),
        ]);
        Ok(stages)
    }

    fn physics<'d>(
        &self,
        source: &Source<'d>,
        euler: &euler::Replay,
    ) -> Result<(CudaGraph<'d>, CUdeviceptr)> {
        use CudaGraphSection::{Capture, Stages};
        use CudaGraphStage::Kernel;
        let gradient = [Kernel(self.scatter.stage(&[]))];
        let search = [
            Kernel(
                self.factor
                    .cooperative_stage()
                    .ok_or("missing cooperative Cholesky")?,
            ),
            Kernel(self.iteration.ray.scale_stage(source)?),
        ];
        let seed = self.seed(source)?;
        let reset = self.reset();
        let mut setup = vec![Stages(&reset)];
        setup.extend(self.initial.sections());
        setup.extend([
            Capture,
            Stages(&gradient),
            Capture,
            Stages(&search),
            Stages(&seed),
        ]);
        // A stock step captures setup, the conditional Newton loop and
        // integration in one graph. Only the loop body may repeat.
        let (graph, _, force) = self.iteration.graph(
            source,
            self.delta,
            Some(euler),
            &setup,
            |ordinal, stream| match ordinal {
                0 => self.contacts.publish(source, stream),
                1 => self.transpose.publish(source, stream),
                2 => {
                    self.scatter.publish(source, stream)?;
                    self.matrix.scatter.enqueue(source.device, stream)
                }
                _ => Err("unexpected capture in Newton setup".into()),
            },
        )?;
        Ok((graph, force))
    }

    fn initialize(&self, source: &Source<'_>, euler: &euler::Replay) -> Result<()> {
        let pose = self.state.pose.ok_or("missing live state")?;
        let [time, overflow, ..] = euler.rollout_fields();
        for (name, ptr, width) in [
            ("euler_input_qpos", pose.position, QPOS),
            ("euler_input_qvel", pose.velocity, DOFS),
            ("qacc_warmstart", self.state.warmstart, DOFS),
            ("euler_input_time", time, 1),
            ("euler_input_overflow", overflow, 1),
        ] {
            let data = source.words::<WORD>(name, STEPS * width)?;
            source
                .device
                .copy_bytes_h2d(ptr, data[..width].repeat(COUNT).as_flattened())?;
        }
        Ok(())
    }

    pub(crate) fn verify(
        self,
        source: &Source<'_>,
        routing: &Routing,
        sparse: &SparseBuffers,
    ) -> Result<()> {
        validate_inputs(source, routing)?;
        let [_, _, _, _, acceleration, mass] = self.iteration.line.convergence_inputs();
        let euler = euler::Replay::prepare(source, self.state, acceleration, mass)?
            .ok_or("native rollout needs Euler integration")?;
        let (physics, force) = self.physics(source, &euler)?;
        let mut history = self.history(source, routing, sparse, &euler, force)?;
        let batch = source.root.join("batch_ctrl.bin").is_file();
        let mut controller = None;
        let targets = if source.root.join("policy_actor.cubin").is_file() {
            let pose = self.state.pose.ok_or("policy needs live state")?;
            controller = Some(Controller::new(
                source,
                pose.position,
                pose.velocity,
                euler.rollout_fields()[0],
                self.controls,
            )?);
            history.push(Field {
                name: "ctrl",
                ptr: self.controls,
                width: MOTORS,
                output: source.output(STEPS * COUNT * MOTORS)?,
            });
            None
        } else {
            Some(controls(source, batch)?)
        };
        let learner = if source.root.join("policy_update.cubin").is_file() {
            let actor = controller.as_ref().ok_or("PPO needs the controller")?;
            Some(learner::Learner::new(
                source.device,
                source.root,
                actor.weights,
                actor.history.training_inputs(),
            )?)
        } else {
            None
        };
        let mut graphs = Vec::new();
        for step in 0..STEPS {
            let controls = if let Some(targets) = &targets {
                let width = COUNT * MOTORS;
                let row = &targets[step * width..(step + 1) * width];
                let transfer = copy(source.upload(row, 0)?, self.controls, width * WORD);
                Some(unsafe { source.device.build_graph(&[transfer])? })
            } else {
                None
            };
            let record: Vec<_> = history.iter().map(|field| field.record(step)).collect();
            graphs.push(unsafe { (controls, source.device.build_graph(&record)?) });
        }
        self.initialize(source, &euler)?;
        let replay = Replay {
            graphs,
            physics,
            controller,
            learner,
        };
        replay.reset()?;
        replay.run(true)?;
        source.device.synchronize()?;
        self.check_faults(source)?;
        check_history(source, &history, batch)?;
        if let Some(actor) = &replay.controller {
            actor.check(source)?;
            actor.history.check(source)?;
        }
        if let Some(learner) = &replay.learner {
            learner.check(true)?;
        }
        if source.root.join("rollout_samples.bin").is_file() {
            self.measure(source, &euler, &replay, &history)?;
        }
        Ok(())
    }

    fn check_faults(&self, source: &Source<'_>) -> Result<()> {
        self.matrix.check_fault(source)?;
        self.delta.check_fault(source)?;
        self.scatter.check_fault(source)?;
        self.transpose.check_fault(source)?;
        if let Some(scatter) = self.iteration.gradient.scatter() {
            scatter.check_fault(source)?;
        }
        if let Some(transpose) = self.iteration.gradient.transpose() {
            transpose.check_fault(source)?;
        }
        let remaining = self.iteration.convergence.remaining(source)?;
        if remaining != 0 {
            return Err(format!("{remaining} Newton worlds still active").into());
        }
        Ok(())
    }

    fn measure(
        &self,
        source: &Source<'_>,
        euler: &euler::Replay,
        replay: &Replay<'_>,
        history: &[Field],
    ) -> Result<()> {
        if !source.standalone || !source.root.join("batch_ctrl.bin").is_file() {
            return Err("timing requires independent standalone worlds".into());
        }
        let samples = u32::from_le_bytes(source.words("rollout_samples", 1)?[0]);
        let mut measurements = Vec::new();
        for sample in 1..=samples {
            self.initialize(source, euler)?;
            replay.reset()?;
            source.device.synchronize()?;
            let start = std::time::Instant::now();
            replay.run(false)?;
            source.device.synchronize()?;
            let elapsed = start.elapsed();
            let seconds = elapsed.as_secs_f64();
            self.check_faults(source)?;
            if let Some(actor) = &replay.controller {
                actor.check(source)?;
            }
            if let Some(learner) = &replay.learner {
                learner.check(false)?;
            }
            for field in history {
                field.check_final(source)?;
            }
            measurements.push(u64::try_from(elapsed.as_nanos())?.to_le_bytes());
            println!(
                "Standalone rollout sample {sample}: {COUNT} worlds, {STEPS} substeps, {:.6} ms, {:.2} world-steps/s, final state verified",
                seconds * 1000.0,
                (COUNT * STEPS) as f64 / seconds
            );
        }
        std::fs::write(
            source.root.join("native_ns.bin"),
            measurements.as_flattened(),
        )?;
        Ok(())
    }

    fn history(
        &self,
        source: &Source<'_>,
        routing: &Routing,
        sparse: &SparseBuffers,
        euler: &euler::Replay,
        force: CUdeviceptr,
    ) -> Result<Vec<Field>> {
        let [time, overflow, step_acceleration, status] = euler.rollout_fields();
        let pose = self.state.pose.ok_or("missing pose")?;
        let [_, _, niter] = self.iteration.convergence.live_status();
        let acceleration = self.iteration.line.convergence_inputs()[4];
        let count = self
            .geometry
            .contacts()
            .count
            .ok_or("missing contact count")?;
        let mut history = Vec::new();
        for (name, ptr, width) in [
            ("status_collision", self.geometry.status(), 1),
            ("status_constraints", self.contacts.status(), 1),
            ("status_euler", status, 1),
            ("contact_count", count, 1),
            ("ne", routing.counts.equalities, 1),
            ("nf", routing.counts.frictions, 1),
            ("nl", routing.counts.limits, 1),
            ("nefc", sparse.active_word, 1),
            ("solver_niter", niter, 1),
            ("qacc", acceleration, DOFS),
            ("qfrc_constraint", force, DOFS),
            ("euler_step_acceleration", step_acceleration, DOFS),
            ("euler_output_qpos", pose.position, QPOS),
            ("euler_output_qvel", pose.velocity, DOFS),
            ("euler_output_time", time, 1),
            ("euler_output_overflow", overflow, 1),
            ("euler_output_qacc_warmstart", self.state.warmstart, DOFS),
        ]
        .into_iter()
        .chain(self.geometry.attachment_outputs())
        {
            history.push(Field {
                name,
                ptr,
                width,
                output: source.output(STEPS * COUNT * width)?,
            });
        }
        Ok(history)
    }
}

struct Replay<'device> {
    graphs: Vec<(Option<CudaGraph<'device>>, CudaGraph<'device>)>,
    physics: CudaGraph<'device>,
    controller: Option<Controller<'device>>,
    learner: Option<learner::Learner<'device>>,
}

impl Replay<'_> {
    fn reset(&self) -> Result<()> {
        if let Some(learner) = &self.learner {
            learner.reset()?;
        }
        Ok(())
    }

    fn run(&self, record: bool) -> Result<()> {
        let collect = record || self.learner.is_some();
        for (step, (controls, snapshot)) in self.graphs.iter().enumerate() {
            if let Some(controls) = controls {
                enqueue([controls])?;
            }
            if let Some(actor) = &self.controller {
                actor.enqueue(step, collect)?;
            }
            enqueue([&self.physics])?;
            if let Some(actor) = &self.controller
                && step % 4 == 3
            {
                actor.after_step(collect)?;
            }
            if record {
                enqueue([snapshot])?;
            }
        }
        if let Some(learner) = &self.learner {
            learner.train()?;
        }
        Ok(())
    }
}

fn validate_inputs(source: &Source<'_>, routing: &Routing) -> Result<()> {
    if !routing.always_constrained {
        return Err("rollout requires at least one permanent friction constraint".into());
    }
    if source
        .words::<WORD>("qfrc_applied", STEPS * DOFS)?
        .iter()
        .any(|&v| f32::from_le_bytes(v) != 0.0)
    {
        return Err("rollout requires zero external forces".into());
    }
    let active = source.words::<WORD>("eq_active", STEPS * 6)?;
    if active.chunks_exact(6).any(|mask| mask != &active[..6]) {
        return Err("rollout requires constant connection masks".into());
    }
    Ok(())
}

fn controls(source: &Source<'_>, batch: bool) -> Result<Vec<[u8; WORD]>> {
    if !batch {
        return Ok(source
            .words::<WORD>("ctrl", STEPS * MOTORS)?
            .chunks_exact(MOTORS)
            .flat_map(|row| row.repeat(COUNT))
            .collect());
    }
    let values = source.words::<WORD>("batch_ctrl", STEPS * COUNT * MOTORS)?;
    let distinct = values[..COUNT * MOTORS]
        .chunks_exact(MOTORS)
        .collect::<std::collections::BTreeSet<_>>();
    if distinct.len() != COUNT {
        return Err("expected independent controls for all rollout worlds".into());
    }
    Ok(values)
}

struct Field {
    name: &'static str,
    ptr: CUdeviceptr,
    output: CUdeviceptr,
    width: usize,
}

impl Field {
    fn check_final(&self, source: &Source<'_>) -> Result<()> {
        let mut actual = vec![[0; WORD]; COUNT * self.width];
        source
            .device
            .copy_bytes_d2h(actual.as_flattened_mut(), self.ptr)?;
        let expected = self.expected(source, true)?;
        if actual != expected[(STEPS - 1) * actual.len()..] {
            return Err(format!("timed rollout diverged in {}", self.name).into());
        }
        Ok(())
    }

    fn record(&self, step: usize) -> CudaGraphStage<'static> {
        let bytes = COUNT * self.width * WORD;
        copy(self.ptr, self.output + (step * bytes) as u64, bytes)
    }

    fn expected(&self, source: &Source<'_>, batch: bool) -> Result<Vec<[u8; WORD]>> {
        match self.name {
            name if name.starts_with("status_") => Ok(vec![[0; WORD]; STEPS * COUNT]),
            name if batch => source.words(&format!("batch_{name}"), STEPS * COUNT * self.width),
            "nefc" => source
                .words::<8>(self.name, STEPS)?
                .into_iter()
                .map(|v| Ok(i32::try_from(i64::from_le_bytes(v))?.to_le_bytes()))
                .collect(),
            _ => source.words(self.name, STEPS * self.width),
        }
    }
}

fn check_history(source: &Source<'_>, history: &[Field], batch: bool) -> Result<()> {
    let mut total = 0;
    let mut first_error = None;
    for field in history {
        let expected = field.expected(source, batch)?;
        let mut actual = vec![[0; WORD]; STEPS * COUNT * field.width];
        source
            .device
            .copy_bytes_d2h(actual.as_flattened_mut(), field.output)?;
        total += actual.len();
        for (i, &word) in actual.iter().enumerate() {
            let step = i / field.width / COUNT;
            let col = i % field.width;
            let target = if batch {
                expected[i]
            } else {
                expected[step * field.width + col]
            };
            if word == target {
                continue;
            }
            let world = (i / field.width) % COUNT;
            let error = format!(
                "rollout step {step}, world {world}, {}[{col}]: got {:#010x}, expected {:#010x}",
                field.name,
                u32::from_le_bytes(word),
                u32::from_le_bytes(target)
            );
            if first_error
                .as_ref()
                .is_none_or(|(earliest, _)| step < *earliest)
            {
                first_error = Some((step, error));
            }
            break;
        }
    }
    if let Some((_, error)) = first_error {
        return Err(error.into());
    }
    let lanes = if batch {
        "independent control streams"
    } else {
        "replicas"
    };
    println!(
        "Native Newton rollout: {total} bitwise values over {STEPS} consecutive substeps in {COUNT} {lanes}, one initial pose"
    );
    Ok(())
}
