// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Sparse setup order follows MuJoCo Warp 4.1.0, solver.py.
// Copyright 2025 The Newton Developers.

//! Advance the checked Newton graph from one state. The trajectory is read
//! back only after all substeps, so no witness can correct an intermediate pose.

use crate::{
    CUdeviceptr, CUmodule, CudaGraph, CudaGraphSection, CudaGraphStage, DOFS, LiveSolver, ROWS,
    Result, Routing, Source, SparseBuffers, State, WORD, collision, contact_rows, euler,
    force_transpose, gradient, gradient_scatter, hessian, iteration,
    policy::Controller,
    resident::{MOTORS, QPOS},
    search, world_count, worlds,
};

use crate::learner::{self, clear, copy, enqueue};
mod atomic;
pub(crate) mod transitions;

// Frozen single-world diagnostics keep 24 snapshots even for longer batch rollouts.
pub(crate) const STEPS: usize = 24;
pub(crate) const DECIMATION: usize = 4;

pub(crate) fn ticks() -> usize {
    learner::decisions() * DECIMATION
}

pub(crate) struct Step<'a> {
    state: &'a State,
    contacts: &'a contact_rows::Replay<'a>,
    geometry: &'a collision::Replay,
    frames: crate::dynamics::ContactFrames,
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
            frames: dynamics.frames().ok_or("missing live dynamics")?,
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
        reset
    }

    fn setup_fields(&self, active: CUdeviceptr) -> crate::setup::Fields {
        let [done, _, iterations] = self.iteration.convergence.live_status();
        let [constraint, _, norm] = self.gradient.outputs();
        let [_, _, search_dot, decrement] = self.factor.outputs;
        let [_, _, scale] = self.iteration.gradient.convergence_inputs();
        crate::setup::Fields {
            rows: active,
            alpha: self.iteration.line.gradient_inputs().0,
            prior: self.state.warmstart,
            smooth: self.state.smooth_acceleration,
            acceleration: self.state.acceleration,
            constraint,
            iterations,
            search_dot,
            done,
            remaining: self.iteration.convergence.remaining_address(),
            norm,
            decrement,
            scale,
            unchanged: self.iteration.gradient.unchanged(),
        }
    }

    // Seed the same buffers used for every subsequent Newton iteration.
    fn seed(&self) -> Vec<CudaGraphStage<'static>> {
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
            stages.push(copy(from, to, world_count() * width * WORD));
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
            stages.push(copy(from, to, world_count() * width * WORD));
        }
        stages
    }

    fn physics<'d>(
        &self,
        source: &Source<'d>,
        euler: &euler::Replay,
        active: CUdeviceptr,
    ) -> Result<(CudaGraph<'d>, CUdeviceptr)> {
        use CudaGraphSection::Stages;
        use CudaGraphStage::Kernel;
        let fields = self.setup_fields(active);
        let [warm, reset_status, skip, initialize] = fields.kernels(source)?;
        let count = source.upload(&[worlds().to_le_bytes()], 0)?;
        let matrix_stages = self.matrix.stages(source)?;
        let [seed_matrix, groups] = matrix_stages.as_slice() else {
            return Err("missing sparse Newton setup stages".into());
        };
        let products = crate::setup::Products {
            done: fields.done,
            residual: self.state.residual,
            force: self.state.row_force,
            state: self.state.row_state,
        };
        let jacobian = self
            .iteration
            .ray
            .initial_jacobian(source, self.state, &products)?;
        let force = self.iteration.rows.initial_rows(source, &products)?;
        let mass = self
            .iteration
            .ray
            .initial_mass(source, self.state, fields.done)?;
        let [force_seed, transpose] = self.transpose.iteration(fields.done, [&[], &[]]);
        let gradient = self.scatter.iteration(fields.done, &[]);

        let factor = self
            .factor
            .cooperative_stage()
            .ok_or("missing cooperative Cholesky")?;
        let [seed_matrix, groups, factor] = fields.matrix_kernels(*seed_matrix, *groups, factor);

        // Warp's sparse setup is serial up to the conditional loop. Publish
        // each reduction before the next consumer reads its destination.
        let head = [
            warm.stage(),
            Kernel(self.iteration.ray.scale_stage(source)?),
            reset_status.stage(),
            jacobian.stage(),
            mass.stage(),
            force.stage(),
            force_seed.stage(),
            transpose.stage(),
        ];
        let mid = [
            copy(count, fields.remaining, WORD),
            skip.stage(),
            initialize.stage(),
            gradient.stage(),
        ];
        let matrix = [seed_matrix.stage(), groups.stage()];
        let probe = source.peak_probe(&self.matrix.scatter, &self.transpose.scatter, 0)?;
        let peaks: Vec<_> = probe.iter().map(iteration::Kernel::stage).collect();
        let search = [factor.stage()];
        let seed = self.seed();
        let reset = self.reset();
        let mut setup = vec![Stages(&reset)];
        setup.extend(self.initial.before_solver());
        let mut publishers = Vec::new();
        setup.extend(head.chunks(1).map(Stages));
        iteration::append_publication(&mut setup, &mut publishers, Some(&self.transpose.scatter));
        setup.extend(mid.chunks(1).map(Stages));
        iteration::append_publication(&mut setup, &mut publishers, self.scatter.publication());
        setup.extend(matrix.chunks(1).map(Stages));
        if !peaks.is_empty() {
            setup.push(Stages(&peaks));
        }
        iteration::append_publication(&mut setup, &mut publishers, Some(&self.matrix.scatter));
        setup.extend([Stages(&search), Stages(&seed)]);
        let (graph, _, force) = self.iteration.graph(
            source,
            self.delta,
            Some(euler),
            &setup,
            |ordinal, stream| {
                if ordinal == 0 {
                    self.contacts.publish(source, stream)
                } else {
                    publishers
                        .get(ordinal - 1)
                        .ok_or("unexpected capture in Newton setup")?
                        .enqueue(source.device, stream)
                }
            },
        )?;
        Ok((graph, force))
    }

    fn episode_resets<'d>(
        &self,
        source: &Source<'d>,
        euler: &euler::Replay,
        controller: Option<&Controller<'_>>,
        updates: usize,
    ) -> Result<Vec<CudaGraph<'d>>> {
        let mut stages = Vec::new();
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
            let initial = source.upload(&data[..width].repeat(world_count()), 0)?;
            stages.push(copy(initial, ptr, world_count() * width * WORD));
        }
        // The state is shared across reset graphs. Only the noise source changes.
        let mut resets = Vec::new();
        for index in 0..updates {
            let mut nodes = stages.clone();
            if index == 0 {
                // Solver overflow bits must survive every tick and episode of a sample.
                let [_, flags, _] = self.iteration.convergence.live_status();
                nodes.push(clear(flags, world_count() * WORD));
            }
            if let Some(actor) = controller {
                let root = learner::episode_path(source.root, index);
                nodes.push(actor.reset_noise(&Source {
                    root: &root,
                    ..*source
                })?);
            }
            // Every copy has a disjoint destination and context-owned storage.
            resets.push(unsafe { source.device.build_graph(&nodes)? });
        }
        Ok(resets)
    }

    pub(crate) fn verify(
        self,
        source: &Source<'_>,
        routing: &Routing,
        sparse: &SparseBuffers,
    ) -> Result<()> {
        validate_inputs(source, routing)?;
        let [_, _, _, _, acceleration, mass] = self.iteration.line.convergence_inputs();
        let euler =
            euler::Replay::prepare(source, self.state, acceleration, mass, self.frames.lanes)?
                .ok_or("native rollout needs Euler integration")?;
        let (physics, force) = self.physics(source, &euler, sparse.active_word)?;
        if !crate::resident_limits::config().mjlab_update.is_empty() {
            return self.mjlab(source, &euler, &physics, sparse.active_word, force);
        }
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
                self.frames.controls,
            )?);
            history.push(Field {
                name: "ctrl",
                ptr: self.frames.controls,
                width: MOTORS,
                output: source.output(ticks() * world_count() * MOTORS)?,
            });
            None
        } else {
            Some(controls(source, batch)?)
        };
        let updates = training_updates(source)?;
        let learner = if source.root.join("policy_update.cubin").is_file() {
            let actor = controller.as_ref().ok_or("PPO needs the controller")?;
            Some(learner::Learner::new_schedule(
                source.device,
                source.root,
                actor.weights,
                actor.history.training_inputs(),
                updates,
            )?)
        } else {
            None
        };
        let mut graphs = Vec::new();
        for step in 0..ticks() {
            let controls = if let Some(targets) = &targets {
                let width = world_count() * MOTORS;
                let row = &targets[step * width..(step + 1) * width];
                let transfer = copy(source.upload(row, 0)?, self.frames.controls, width * WORD);
                Some(unsafe { source.device.build_graph(&[transfer])? })
            } else {
                None
            };
            let record: Vec<_> = history.iter().map(|field| field.record(step)).collect();
            graphs.push(unsafe { (controls, source.device.build_graph(&record)?) });
        }
        let replay = Replay {
            resets: self.episode_resets(source, &euler, controller.as_ref(), updates)?,
            graphs,
            physics,
            controller,
            learner,
        };
        self.verify_schedule(source, &replay, &history, batch)?;
        if source.peaks.is_none() && source.root.join("rollout_samples.bin").is_file() {
            self.measure(source, &replay, &history)?;
        }
        Ok(())
    }

    fn mjlab(
        &self,
        source: &Source<'_>,
        euler: &euler::Replay,
        physics: &CudaGraph<'_>,
        nefc: CUdeviceptr,
        force: CUdeviceptr,
    ) -> Result<()> {
        let pose = self
            .state
            .pose
            .ok_or("MJLab needs live positions and velocities")?;
        let [time, overflow, _, status] = euler.rollout_fields();
        let [_, flags, iterations] = self.iteration.convergence.live_status();
        let addresses = crate::policy::Addresses {
            position: pose.position,
            velocity: pose.velocity,
            warmstart: self.state.warmstart,
            time,
            controls: self.frames.controls,
            iterations,
            nefc,
            overflow,
            stages: [
                self.frames.positions,
                self.frames.orientations,
                self.state.mass_matrix,
                self.state.smooth_force,
                self.state.smooth_acceleration,
                force,
            ],
            statuses: [
                ("collision", self.geometry.status()),
                ("constraints", self.contacts.status()),
                ("solver", flags),
                ("Euler", status),
            ],
        };
        source
            .device
            .copy_bytes_h2d(flags, &vec![0; world_count() * WORD])?;
        crate::policy::verify_update(source, addresses, physics)?;
        if !crate::resident_limits::config().mjlab_recorded_physics {
            self.check_faults(source)?;
        }
        Ok(())
    }

    fn verify_schedule(
        &self,
        source: &Source<'_>,
        replay: &Replay<'_>,
        history: &[Field],
        batch: bool,
    ) -> Result<()> {
        replay.reset()?;
        for index in 0..replay.resets.len() {
            let root = learner::episode_path(source.root, index);
            let episode = Source {
                root: &root,
                ..*source
            };
            replay.run(index, true)?;
            source.device.synchronize()?;
            self.check_faults(source)?;
            if source.atomic_scatter {
                return atomic::audit(source, replay, history, true);
            }
            check_history(&episode, history, batch)?;
            if let Some(actor) = &replay.controller {
                actor.check(&episode)?;
                actor.history.check(&episode)?;
            }
            if let Some(learner) = &replay.learner {
                learner.check_at(index, true)?;
            }
        }
        Ok(())
    }

    fn check_faults(&self, source: &Source<'_>) -> Result<()> {
        self.iteration.rows.check_fault(source)?;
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
        if let Some(module) = source.direct_scatter {
            let (address, bytes) = source.device.module_global(module, "RumocaBinnedInvalid")?;
            let mut invalid = [0; 4];
            if bytes != invalid.len() {
                return Err("invalid binned scatter status layout".into());
            }
            source.device.copy_bytes_d2h(&mut invalid, address)?;
            if invalid != [0; 4] {
                return Err("out-of-range or nonfinite binned scatter contribution".into());
            }
        }
        let remaining = self.iteration.convergence.remaining(source)?;
        if remaining != 0 {
            return Err(format!("{remaining} Newton worlds still active").into());
        }
        Ok(())
    }

    fn measure(&self, source: &Source<'_>, replay: &Replay<'_>, history: &[Field]) -> Result<()> {
        if !source.standalone || !source.root.join("batch_ctrl.bin").is_file() {
            return Err("timing requires independent standalone worlds".into());
        }
        let samples = u32::from_le_bytes(source.words("rollout_samples", 1)?[0]);
        let mut measurements = Vec::new();
        let updates = replay.resets.len();
        let steps = ticks();
        let root = learner::episode_path(source.root, updates - 1);
        let last = Source {
            root: &root,
            ..*source
        };
        crate::estimate::predict(
            source.device,
            updates,
            || replay.reset(),
            || replay.run_updates(),
        )?;
        for sample in 1..=samples {
            replay.reset()?;
            source.device.synchronize()?;
            let start = std::time::Instant::now();
            replay.run_updates()?;
            source.device.synchronize()?;
            let elapsed = start.elapsed();
            let seconds = elapsed.as_secs_f64();
            self.check_faults(source)?;
            Self::check_sample(source, replay, history, &last)?;
            measurements.push(u64::try_from(elapsed.as_nanos())?.to_le_bytes());
            let status = if source.atomic_scatter {
                "nondeterministic reductions, throughput only"
            } else {
                "deterministic reductions, final state verified"
            };
            println!(
                "Standalone rollout sample {sample}: {} worlds, {updates} × {steps} substeps, {:.6} ms, {:.2} world-steps/s, {status}",
                world_count(),
                seconds * 1000.0,
                (world_count() * steps * updates) as f64 / seconds
            );
        }
        let file = if source.atomic_scatter {
            "atomic_ns.bin"
        } else {
            "native_ns.bin"
        };
        std::fs::write(source.root.join(file), measurements.as_flattened())?;
        Ok(())
    }

    fn check_sample(
        source: &Source<'_>,
        replay: &Replay<'_>,
        history: &[Field],
        last: &Source<'_>,
    ) -> Result<()> {
        if source.atomic_scatter {
            return atomic::audit(source, replay, history, false);
        }
        if let Some(actor) = &replay.controller {
            actor.check(source)?;
        }
        if let Some(learner) = &replay.learner {
            learner.check_at(replay.resets.len() - 1, false)?;
        }
        history.iter().try_for_each(|field| field.check_final(last))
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
        let [_, solver_flags, niter] = self.iteration.convergence.live_status();
        let acceleration = self.iteration.line.convergence_inputs()[4];
        let count = self
            .geometry
            .contacts()
            .count
            .ok_or("missing contact count")?;
        let mut history = Vec::new();
        let [_, initial, initial_dot] = self.gradient.outputs();
        let [_, final_grad, final_dot, _] = self.iteration.gradient.outputs;
        let audit_gradients = source.root.join("batch_initial_grad.bin").try_exists()?
            || !self.scatter.uses_records();
        let gradients = [
            ("initial_grad", initial, DOFS),
            ("initial_grad_dot", initial_dot, 1),
            ("final_grad", final_grad, DOFS),
            ("final_grad_dot", final_dot, 1),
        ];
        for (name, ptr, width) in [
            ("status_collision", self.geometry.status(), 1),
            ("status_constraints", self.contacts.status(), 1),
            ("status_solver", solver_flags, 1),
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
        .chain(gradients.into_iter().filter(|_| audit_gradients))
        .chain(self.geometry.attachment_outputs())
        {
            history.push(Field {
                name,
                ptr,
                width,
                output: source.output(ticks() * world_count() * width)?,
            });
        }
        Ok(history)
    }
}

fn training_updates(source: &Source<'_>) -> Result<usize> {
    if !source.root.join("training_updates.bin").try_exists()? {
        return Ok(1);
    }
    if !source.root.join("policy_update.cubin").is_file() || !source.standalone {
        return Err("training updates require standalone PPO".into());
    }
    let count = i64::from_le_bytes(source.words("training_updates", 1)?[0]);
    if count <= 0 {
        return Err("training update count must be positive".into());
    }
    Ok(count.try_into()?)
}

struct Replay<'device> {
    resets: Vec<CudaGraph<'device>>,
    graphs: Vec<(Option<CudaGraph<'device>>, CudaGraph<'device>)>,
    physics: CudaGraph<'device>,
    controller: Option<Controller<'device>>,
    learner: Option<learner::Learner<'device>>,
}

impl Replay<'_> {
    fn reset(&self) -> Result<()> {
        enqueue([&self.resets[0]])?;
        if let Some(learner) = &self.learner {
            learner.reset()?;
        }
        Ok(())
    }

    fn run_updates(&self) -> Result<()> {
        for index in 0..self.resets.len() {
            self.run(index, false)?;
        }
        Ok(())
    }

    fn run(&self, index: usize, record: bool) -> Result<()> {
        // The first pose and optimizer initialization are outside timing.
        // Episode boundaries inside a sample keep the policy and Adam moments live.
        if index != 0 {
            enqueue([&self.resets[index]])?;
        }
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
                && (step + 1).is_multiple_of(DECIMATION)
            {
                actor.after_step(collect)?;
            }
            if record {
                enqueue([snapshot])?;
            }
        }
        if let Some(learner) = &self.learner {
            learner.train_at(index)?;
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
    if active
        .as_chunks::<6>()
        .0
        .iter()
        .any(|mask| mask != &active[..6])
    {
        return Err("rollout requires constant connection masks".into());
    }
    Ok(())
}

fn controls(source: &Source<'_>, batch: bool) -> Result<Vec<[u8; WORD]>> {
    if !batch {
        return Ok(source
            .words::<WORD>("ctrl", STEPS * MOTORS)?
            .as_chunks::<MOTORS>()
            .0
            .iter()
            .flat_map(|row| row.repeat(world_count()))
            .collect());
    }
    let values = source.words::<WORD>("batch_ctrl", ticks() * world_count() * MOTORS)?;
    let distinct = values[..world_count() * MOTORS]
        .as_chunks::<MOTORS>()
        .0
        .iter()
        .collect::<std::collections::BTreeSet<_>>();
    if distinct.len() != world_count() {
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
        let mut actual = vec![[0; WORD]; world_count() * self.width];
        source
            .device
            .copy_bytes_d2h(actual.as_flattened_mut(), self.ptr)?;
        let expected = self.expected(source, true)?;
        if actual != expected[(ticks() - 1) * actual.len()..] {
            return Err(format!("timed rollout diverged in {}", self.name).into());
        }
        Ok(())
    }

    fn record(&self, step: usize) -> CudaGraphStage<'static> {
        let bytes = world_count() * self.width * WORD;
        copy(self.ptr, self.output + (step * bytes) as u64, bytes)
    }

    fn expected(&self, source: &Source<'_>, batch: bool) -> Result<Vec<[u8; WORD]>> {
        match self.name {
            name if name.starts_with("status_") => Ok(vec![[0; WORD]; ticks() * world_count()]),
            name if batch => source.words(
                &format!("batch_{name}"),
                ticks() * world_count() * self.width,
            ),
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
        let mut actual = vec![[0; WORD]; ticks() * world_count() * field.width];
        source
            .device
            .copy_bytes_d2h(actual.as_flattened_mut(), field.output)?;
        total += actual.len();
        for (i, &word) in actual.iter().enumerate() {
            let step = i / field.width / world_count();
            let col = i % field.width;
            let target = if batch {
                expected[i]
            } else {
                expected[step * field.width + col]
            };
            if word == target {
                continue;
            }
            let world = (i / field.width) % world_count();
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
        "Native Newton rollout: {total} bitwise values over {} consecutive substeps in {} {lanes}, one initial pose",
        ticks(),
        world_count()
    );
    Ok(())
}
