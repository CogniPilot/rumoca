// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the generated policy to live SONIC state and motor controls.
//! Decisions occur at 50 Hz. The Modelica drive runs at 200 Hz using the held action.

mod mjlab;
mod seed;
mod witness;
pub(crate) use mjlab::verify_update;
pub(crate) use witness::Addresses;

use crate::{
    Arg::{Address, Float64, Unsigned},
    CUdeviceptr, CUmodule, CUstream, CudaGraphStage, Result, Source, WORD,
    iteration::Kernel,
    learner::decisions,
    resident::{DOFS, MOTORS, QPOS},
    rollout::{
        DECIMATION, STEPS, ticks,
        transitions::{Graph, History},
    },
    sonic_free_prefix::policy_bridge::mapping::{ACTIONS, Mapping, upload_indices},
    world_count, worlds,
};
use std::cell::Cell;

const FEATURES: usize = 32;
fn refreshes() -> usize {
    ticks() + 2 * decisions()
}

const BLOCK: u32 = 128;

fn noise_cells() -> usize {
    decisions() * world_count() * ACTIONS
}

fn offset(base: CUdeviceptr, index: usize) -> CUdeviceptr {
    base + (index * size_of::<f64>()) as u64
}

struct Layout {
    y: usize,
    p: usize,
    workspace: usize,
    observation: usize,
    action: usize,
    reward: usize,
    terminal: usize,
    command: usize,
    standing: usize,
}

impl Layout {
    fn read(source: &Source<'_>) -> Result<Self> {
        let words: [[u8; WORD]; 10] = source
            .words("policy_layout", 10)?
            .try_into()
            .map_err(|_| "missing SONIC policy layout fields")?;
        let [
            y,
            p,
            workspace,
            observation,
            action,
            effort,
            reward,
            terminal,
            command,
            standing,
        ] = words.map(|w| u32::from_le_bytes(w) as usize);
        // The bridge and layout are emitted together. Workspace size can change
        // with compiler allocation decisions, independently of signal widths.
        if workspace == 0 {
            return Err("missing policy workspace size".into());
        }
        for (start, width, stride) in [
            (observation, FEATURES, y),
            (action, ACTIONS, p),
            (effort, ACTIONS, y),
            (reward, 1, y),
            (terminal, 1, y),
            (command, 3, p),
            (standing, ACTIONS, p),
        ] {
            if start.checked_add(width).is_none_or(|end| end > stride) {
                return Err("invalid SONIC 089 policy signal range".into());
            }
        }
        Ok(Self {
            y,
            p,
            workspace,
            observation,
            action,
            reward,
            terminal,
            command,
            standing,
        })
    }
}

struct Signals {
    layout: Layout,
    module: CUmodule,
    y: CUdeviceptr,
    p: CUdeviceptr,
    status: CUdeviceptr,
}

impl Signals {
    fn history(&self, source: &Source<'_>) -> Result<History> {
        let layout = &self.layout;
        History::new(
            source,
            [
                (offset(self.y, layout.observation), layout.y),
                (offset(self.p, layout.action), layout.p),
                (offset(self.y, layout.reward), layout.y),
                (offset(self.y, layout.terminal), layout.y),
            ],
        )
    }

    fn initialize(
        source: &Source<'_>,
        mapping: &Mapping,
        pose: &[f32],
        status_rows: usize,
    ) -> Result<Self> {
        let device = source.device;
        let layout = Layout::read(source)?;
        let module = device.load_cubin(&source.root.join("policy_signals.cubin"))?;
        let workspace = device.alloc_bytes(world_count() * layout.workspace)?;
        let y = device.alloc::<f64>(world_count() * layout.y)?;
        let p = device.alloc::<f64>(world_count() * layout.p)?;
        let attach = Kernel::bind(
            source,
            module,
            "Agibot089PolicySignals_typed_workspace_attach",
            ([1; 3], [1; 3], 0),
            vec![Address(workspace)],
            &[],
        )?;
        let starts = Kernel::linear(
            source,
            module,
            "Agibot089PolicySignals_load_starts_batch",
            1,
            BLOCK,
            vec![
                Address(y),
                Address(p),
                Unsigned(layout.y as u32),
                Unsigned(layout.p as u32),
                Unsigned(worlds()),
            ],
            &[0],
        )?;
        // All modules and their allocations are owned by this context until the rollout ends.
        unsafe {
            device
                .build_graph(&[attach.stage(), starts.stage()])?
                .enqueue(CUstream::null())?;
        }
        // Keep generated defaults (e.g. actionScale) and override only task inputs at startup.
        let mut initial = vec![0.0; layout.p];
        device.copy_d2h(&mut initial, p)?;
        initial[layout.command..layout.command + 3].copy_from_slice(&[0.25, 0.0, 0.0]);
        for (joint, &coordinate) in mapping.position.iter().enumerate() {
            initial[layout.standing + joint] = f64::from(pose[coordinate]);
        }
        device.copy_h2d(p, &initial.repeat(world_count()))?;
        Ok(Self {
            layout,
            module,
            y,
            p,
            status: source.output(world_count() * status_rows)?,
        })
    }

    fn check(&self, device: &rumoca_exec_cuda::CudaDriver, count: usize) -> Result<()> {
        let mut status = vec![[0; WORD]; world_count() * count];
        device.copy_bytes_d2h(status.as_flattened_mut(), self.status)?;
        for (index, word) in status.into_iter().enumerate() {
            let code = i32::from_le_bytes(word);
            if code != 0 {
                return Err(format!(
                    "policy refresh {} lane {} returned {code}",
                    index / world_count(),
                    index % world_count()
                )
                .into());
            }
        }
        Ok(())
    }

    fn refresh(&self, source: &Source<'_>, index: usize, parent: usize) -> Result<Kernel> {
        // Keep each return code until the run is checked, including pre-actor refreshes.
        let status = self.status + (index * world_count() * WORD) as u64;
        Kernel::linear(
            source,
            self.module,
            "Agibot089PolicySignals_refresh_batch",
            1,
            BLOCK,
            vec![
                Float64(0.0),
                Address(self.y),
                Address(self.p),
                Address(status),
                Unsigned(self.layout.y as u32),
                Unsigned(self.layout.p as u32),
                Unsigned(worlds()),
            ],
            &[parent],
        )
    }
}

struct Drive {
    signals: Signals,
    bridge: CUmodule,
    gather: Kernel,
    held: Kernel,
    updated: Kernel,
}

impl Drive {
    fn new(
        source: &Source<'_>,
        position: CUdeviceptr,
        velocity: CUdeviceptr,
        time: CUdeviceptr,
        controls: CUdeviceptr,
        pose: &[f32],
        status_rows: usize,
    ) -> Result<Self> {
        let device = source.device;
        let mapping = Mapping::from_archive(source.root)?;
        let signals = Signals::initialize(source, &mapping, pose, status_rows)?;
        let bridge = device.load_cubin(&source.root.join("policy_signals_bridge.cubin"))?;
        let gather = Kernel::linear(
            source,
            bridge,
            "sonic_policy_gather_state",
            1,
            BLOCK,
            vec![
                Address(signals.p),
                Address(position),
                Address(velocity),
                Address(time),
                Address(upload_indices(device, &mapping.position)?),
                Address(upload_indices(device, &mapping.velocity)?),
                Unsigned(worlds()),
                Unsigned(QPOS as u32),
                Unsigned(DOFS as u32),
            ],
            &[],
        )?;
        // The remaining two motors have no policy output. Nothing else writes these controls.
        let idle = vec![0.0f32; world_count() * MOTORS];
        device.copy_h2d(controls, &idle)?;
        let motors = upload_indices(device, &mapping.motors)?;
        let scatter = |parent| {
            Kernel::linear(
                source,
                bridge,
                "sonic_policy_scatter_motor",
                ACTIONS as u32,
                BLOCK,
                vec![
                    Address(signals.y),
                    Address(controls),
                    Address(motors),
                    Unsigned(worlds()),
                    Unsigned(MOTORS as u32),
                ],
                &[parent],
            )
        };
        let held = scatter(1)?;
        let updated = scatter(3)?;
        Ok(Self {
            signals,
            bridge,
            gather,
            held,
            updated,
        })
    }
}

struct Actor {
    module: CUmodule,
    weights: CUdeviceptr,
    noise: CUdeviceptr,
}

impl Actor {
    fn load(source: &Source<'_>) -> Result<Self> {
        let weights = source.words::<8>("policy_weights", ACTIONS * FEATURES)?;
        if weights.iter().any(|&w| !f64::from_le_bytes(w).is_finite()) {
            return Err("nonfinite input in policy_weights".into());
        }
        Ok(Self {
            module: source
                .device
                .load_cubin(&source.root.join("policy_actor.cubin"))?,
            // The critic occupies the last row and starts at zero.
            weights: source.upload(&weights, FEATURES)?,
            noise: source.device.alloc::<f64>(noise_cells())?,
        })
    }

    fn infer(&self, source: &Source<'_>, signals: &Signals, decision: usize) -> Result<Kernel> {
        let ports = &signals.layout;
        Kernel::linear(
            source,
            self.module,
            "hosted_policy_actor",
            ACTIONS as u32,
            BLOCK,
            vec![
                Address(self.weights),
                Address(offset(signals.y, ports.observation)),
                Address(offset(self.noise, decision * world_count() * ACTIONS)),
                Address(offset(signals.p, ports.action)),
                Unsigned(worlds()),
                Unsigned(ACTIONS as u32),
                Unsigned(1),
                Unsigned(ports.y as u32),
                Unsigned(ports.p as u32),
            ],
            &[1],
        )
    }
}

pub(crate) struct Controller<'device> {
    pub(crate) weights: CUdeviceptr,
    pub(crate) history: History,
    noise: CUdeviceptr,
    signals: Signals,
    steps: Vec<Graph<'device>>,
    transitions: Vec<Graph<'device>>,
    pending: Cell<Option<usize>>,
}

impl<'device> Controller<'device> {
    pub(crate) fn new(
        source: &Source<'device>,
        position: CUdeviceptr,
        velocity: CUdeviceptr,
        time: CUdeviceptr,
        controls: CUdeviceptr,
    ) -> Result<Self> {
        let initial = source.words::<WORD>("euler_input_qpos", STEPS * QPOS)?;
        let pose: Vec<_> = initial[..QPOS]
            .iter()
            .copied()
            .map(f32::from_le_bytes)
            .collect();
        let Drive {
            signals,
            gather,
            held,
            updated,
            ..
        } = Drive::new(
            source,
            position,
            velocity,
            time,
            controls,
            &pose,
            refreshes(),
        )?;
        let actor = Actor::load(source)?;
        let history = signals.history(source)?;
        let mut steps = Vec::with_capacity(ticks());
        let mut transitions = Vec::with_capacity(decisions());
        for step in 0..ticks() {
            let refresh = signals.refresh(source, step, 0)?;
            let mut nodes = vec![gather.stage(), refresh.stage()];
            let (infer, drive);
            if step % DECIMATION == 0 {
                let decision = step / DECIMATION;
                infer = actor.infer(source, &signals, decision)?;
                drive = signals.refresh(source, ticks() + decision, 2)?;
                nodes.extend([infer.stage(), drive.stage(), updated.stage()]);
                steps.push(history.drive(source, decision, nodes)?);
                let reward = signals.refresh(source, ticks() + decisions() + decision, 0)?;
                // Transition reads the updated physics pose while retaining the action.
                transitions.push(history.transition(
                    source,
                    decision,
                    vec![gather.stage(), reward.stage()],
                )?);
            } else {
                nodes.push(held.stage());
                steps.push(Graph::plain(source, &nodes)?);
            }
        }
        Ok(Self {
            weights: actor.weights,
            noise: actor.noise,
            history,
            signals,
            steps,
            transitions,
            pending: Cell::new(None),
        })
    }

    pub(crate) fn reset_noise(&self, episode: &Source<'_>) -> Result<CudaGraphStage<'static>> {
        let values = episode.words::<8>("policy_noise", noise_cells())?;
        if values.iter().any(|&w| !f64::from_le_bytes(w).is_finite()) {
            return Err("nonfinite input in policy_noise".into());
        }
        Ok(crate::learner::copy(
            episode.upload(&values, 0)?,
            self.noise,
            noise_cells() * size_of::<f64>(),
        ))
    }

    pub(crate) fn enqueue(&self, substep: usize, record: bool) -> Result<()> {
        let graph = self
            .steps
            .get(substep)
            .ok_or("policy noise schedule exhausted")?;
        if self.pending.get().is_some() {
            return Err("missing policy transition refresh".into());
        }
        // The solver uses this same stream, so each gather sees the preceding Euler output.
        graph.enqueue(record)?;
        if (substep + 1).is_multiple_of(DECIMATION) {
            self.pending.set(Some(substep / DECIMATION));
        }
        Ok(())
    }

    pub(crate) fn after_step(&self, record: bool) -> Result<()> {
        let index = self
            .pending
            .take()
            .ok_or("unexpected policy transition refresh")?;
        // Serialized after the last integration of this action on the solver stream.
        self.transitions[index].enqueue(record)
    }

    pub(crate) fn check_atomic(&self, source: &Source<'_>) -> Result<()> {
        self.check(source)?;
        if self.pending.get().is_some() {
            return Err("missing final policy transition".into());
        }
        let expected = source.words::<8>("policy_noise", noise_cells())?;
        let mut noise = vec![[0; 8]; expected.len()];
        source
            .device
            .copy_bytes_d2h(noise.as_flattened_mut(), self.noise)?;
        if noise != expected {
            return Err("atomic rollout used different policy noise".into());
        }
        self.history.check_atomic(source)
    }

    pub(crate) fn check(&self, source: &Source<'_>) -> Result<()> {
        self.signals.check(source.device, refreshes())
    }
}
