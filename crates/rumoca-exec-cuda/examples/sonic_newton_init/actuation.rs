// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the checked motor, smooth-force, and inertia stages before Newton.

use crate::{
    Arg, BLOCK, CUdeviceptr, CUmodule, CudaGraphStage, DOFS, Result, Source, State, compare,
    dynamics, euler::Pose, inertia_abi, iteration::Kernel, world_count, worlds,
};

const MOTORS: usize = 31;
const JOINTS: usize = 44;

struct Buffers {
    length: CUdeviceptr,
    velocity: CUdeviceptr,
    moment: CUdeviceptr,
    row_width: CUdeviceptr,
    row_address: CUdeviceptr,
    column: CUdeviceptr,
    effort: CUdeviceptr,
    actuator: CUdeviceptr,
}

impl Buffers {
    fn allocate(source: &Source<'_>) -> Result<Self> {
        let motor = || source.output(world_count() * MOTORS);
        Ok(Self {
            length: motor()?,
            velocity: motor()?,
            moment: motor()?,
            row_width: motor()?,
            row_address: motor()?,
            column: motor()?,
            effort: motor()?,
            actuator: source.output(world_count() * DOFS)?,
        })
    }

    fn transmission(&self) -> [Arg; 4] {
        [self.row_width, self.row_address, self.column, self.moment].map(Arg::Address)
    }
}

struct MotorInputs<'a, 'device> {
    source: &'a Source<'device>,
    module: CUmodule,
    buffers: &'a Buffers,
}

impl MotorInputs<'_, '_> {
    fn launch(
        &self,
        entry: &str,
        width: usize,
        mut arguments: Vec<Arg>,
        predecessors: &[usize],
    ) -> Result<Kernel> {
        arguments.push(Arg::Unsigned(worlds()));
        Kernel::linear(
            self.source,
            self.module,
            entry,
            width as u32,
            BLOCK,
            arguments,
            predecessors,
        )
    }

    fn movement(&self, pose: Pose) -> Result<[Kernel; 2]> {
        use Arg::Address;
        let field = |name, width| self.source.field::<4>(name, width);
        let mut transmission = vec![
            field("jnt_qposadr", JOINTS)?,
            field("jnt_dofadr", JOINTS)?,
            field("actuator_trnid", 2 * MOTORS)?,
            field("actuator_gear", 6 * MOTORS)?,
            Address(pose.position),
            Address(self.buffers.length),
        ];
        transmission.extend(self.buffers.transmission());
        let mut speed = self.buffers.transmission().to_vec();
        speed.extend([Address(pose.velocity), Address(self.buffers.velocity)]);
        Ok([
            self.launch("SonicMotorTransmission", MOTORS, transmission, &[])?,
            self.launch("SonicMotorVelocity", MOTORS, speed, &[0])?,
        ])
    }

    fn efforts(&self, smooth: CUdeviceptr) -> Result<[Kernel; 5]> {
        use Arg::Address;
        let field = |name, width| self.source.field::<4>(name, width);
        let effort = Address(self.buffers.effort);
        let actuator = Address(self.buffers.actuator);
        let control = vec![
            field("actuator_ctrladr", MOTORS)?,
            field("actuator_gainprm", 10 * MOTORS)?,
            field("ctrl", world_count() * MOTORS)?,
            effort.clone(),
        ];
        let mut scatter = self.buffers.transmission().to_vec();
        scatter.extend([effort, actuator.clone()]);
        let limit = vec![
            field("jnt_actfrclimited", JOINTS)?,
            field("jnt_actgravcomp", JOINTS)?,
            field("jnt_actfrcrange", 2 * JOINTS)?,
            field("dof_jntid", DOFS)?,
            field("qfrc_gravcomp", world_count() * DOFS)?,
            actuator.clone(),
        ];
        let smooth = vec![
            field("qfrc_passive", world_count() * DOFS)?,
            field("qfrc_bias", world_count() * DOFS)?,
            actuator.clone(),
            field("qfrc_applied", world_count() * DOFS)?,
            Address(smooth),
        ];
        Ok([
            self.launch("SonicMotorForce", MOTORS, control, &[])?,
            self.launch("SonicClearActuatorForce", DOFS, vec![actuator], &[])?,
            self.launch("SonicScatterActuatorForce", MOTORS, scatter, &[0, 2, 3])?,
            self.launch("SonicLimitActuatorForce", DOFS, limit, &[4])?,
            self.launch("SonicSmoothForce", DOFS, smooth, &[5])?,
        ])
    }
}

pub(crate) struct Replay {
    outputs: Vec<dynamics::Output>,
    kernels: [Vec<Kernel>; 4],
    frames: Option<dynamics::ContactFrames>,
    collision: Option<crate::collision::Replay>,
}

impl Replay {
    pub(crate) fn prepare(source: &Source<'_>, state: &State) -> Result<Option<Self>> {
        let artifact = source.root.join("actuation.cubin");
        if !artifact.is_file() {
            return Ok(None);
        }
        let (mut kernels, mut outputs, frames, collision) = if dynamics::enabled(source) {
            let dynamics::Prepared {
                kernels,
                outputs,
                frames,
                collision,
            } = dynamics::prepare(source, state)?;
            (kernels, outputs, Some(frames), collision)
        } else {
            let (kernels, outputs) = Self::prepare_actuation(source, state, &artifact)?;
            ([vec![], vec![], vec![], kernels], outputs, None, None)
        };
        let forces = &mut kernels[3];
        forces.push(bind_smooth_solve(source, state, forces.len() - 1)?);
        outputs.push(("qacc_smooth", state.smooth_acceleration, DOFS));
        Ok(Some(Self {
            outputs,
            kernels,
            frames,
            collision,
        }))
    }

    fn prepare_actuation(
        source: &Source<'_>,
        state: &State,
        artifact: &std::path::Path,
    ) -> Result<(Vec<Kernel>, Vec<dynamics::Output>)> {
        let pose = state
            .pose
            .ok_or("live actuation requires a resident Euler pose")?;
        let buffers = Buffers::allocate(source)?;
        let binding = MotorInputs {
            source,
            module: source.device.load_cubin(artifact)?,
            buffers: &buffers,
        };
        let mut kernels = Vec::from(binding.movement(pose)?);
        kernels.extend(binding.efforts(state.smooth_force)?);
        let outputs = vec![
            ("actuator_length", buffers.length, MOTORS),
            ("actuator_velocity", buffers.velocity, MOTORS),
            ("actuator_moment", buffers.moment, MOTORS),
            ("moment_rownnz", buffers.row_width, MOTORS),
            ("moment_rowadr", buffers.row_address, MOTORS),
            ("moment_colind", buffers.column, MOTORS),
            ("actuator_force", buffers.effort, MOTORS),
            ("qfrc_actuator", buffers.actuator, DOFS),
            ("qfrc_smooth", state.smooth_force, DOFS),
        ];
        Ok((kernels, outputs))
    }

    pub(crate) fn stages(&self) -> [Vec<CudaGraphStage<'_>>; 4] {
        self.kernels
            .each_ref()
            .map(|phase| phase.iter().map(Kernel::stage).collect())
    }

    pub(crate) fn frames(&self) -> Option<dynamics::ContactFrames> {
        self.frames
    }

    pub(crate) fn collision(&self) -> Option<&crate::collision::Replay> {
        self.collision.as_ref()
    }

    pub(crate) fn compare(&self, source: &Source<'_>) -> Result<usize> {
        let mut compared = 0;
        for &(name, address, width) in &self.outputs {
            compared += compare(source, name, address, width, |_| width)?;
        }
        let boundary = if dynamics::enabled(source) {
            "Dynamics"
        } else {
            "Actuation"
        };
        println!(
            "{boundary} to Newton: {compared} bitwise values across {} captured systems",
            world_count()
        );
        if let Some(collision) = &self.collision {
            compared += collision.compare(source)?;
        }
        Ok(compared)
    }
}

fn bind_smooth_solve(source: &Source<'_>, state: &State, predecessor: usize) -> Result<Kernel> {
    let abi = inertia_abi::InertiaAbi::new(source.device)?;
    let module = source
        .device
        .load_cubin(&source.root.join("inertia_abi.cubin"))?;
    let gather = source.upload(&source.words::<4>("mass_tile_indices", DOFS * DOFS)?, 0)?;
    Kernel::bind(
        source,
        module,
        inertia_abi::ENTRY,
        (
            [worlds(), 1, 1],
            [inertia_abi::LANES, 1, 1],
            inertia_abi::shared_bytes(source.device, module)?,
        ),
        abi.arguments(
            world_count(),
            inertia_abi::Solve {
                gather,
                mass: state.mass_matrix,
                rhs: state.smooth_force,
                output: state.smooth_acceleration,
            },
            None,
        ),
        &[predecessor],
    )
}
