// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Consume the live Newton mass product in the Euler or rigid direct-motor implicitfast schedule.

use crate::{
    Arg, BLOCK, CUdeviceptr, CUmodule, CudaGraphStage, DOFS, MASS, Result, Source, State, compare,
    inertia_abi, iteration::Kernel, world_count, worlds,
};

const JOINTS: usize = 44;
const POSITIONS: usize = 68;

#[derive(Clone, Copy)]
pub(crate) struct Pose {
    pub(crate) position: CUdeviceptr,
    pub(crate) velocity: CUdeviceptr,
}

impl Pose {
    pub(crate) fn read(source: &Source<'_>) -> Result<Option<Self>> {
        if !source.root.join("euler.cubin").is_file() {
            return Ok(None);
        }
        Ok(Some(Self {
            position: source.input("euler_input_qpos", POSITIONS)?,
            velocity: source.input("euler_input_qvel", DOFS)?,
        }))
    }
}

struct Buffers {
    mass_matrix: CUdeviceptr,
    acceleration: CUdeviceptr,
    mass_acceleration: CUdeviceptr,
    position: CUdeviceptr,
    velocity: CUdeviceptr,
    time: CUdeviceptr,
    overflow: CUdeviceptr,
    damped_mass: CUdeviceptr,
    step_acceleration: CUdeviceptr,
    warmstart: CUdeviceptr,
    euler_status: CUdeviceptr,
}

impl Buffers {
    fn new(
        source: &Source<'_>,
        state: &State,
        acceleration: CUdeviceptr,
        mass_acceleration: CUdeviceptr,
        pose: Pose,
    ) -> Result<Self> {
        Ok(Self {
            mass_matrix: state.mass_matrix,
            acceleration,
            mass_acceleration,
            position: pose.position,
            velocity: pose.velocity,
            time: source.input("euler_input_time", 1)?,
            overflow: source.input("euler_input_overflow", 1)?,
            damped_mass: source.output(world_count() * MASS)?,
            step_acceleration: source.output(world_count() * DOFS)?,
            warmstart: state.warmstart,
            euler_status: source.upload(&vec![[0; 4]; world_count()], 0)?,
        })
    }

    fn bind_damped_solve(&self, source: &Source<'_>, mass_stage: usize) -> Result<Kernel> {
        let abi = inertia_abi::InertiaAbi::new(source.device)?;
        let inertia = source
            .device
            .load_cubin(&source.root.join("inertia_abi.cubin"))?;
        let gather = source.upload(&source.words::<4>("mass_tile_indices", DOFS * DOFS)?, 0)?;
        Kernel::bind(
            source,
            inertia,
            inertia_abi::ENTRY,
            (
                [worlds(), 1, 1],
                [inertia_abi::LANES, 1, 1],
                inertia_abi::shared_bytes(source.device, inertia)?,
            ),
            abi.arguments(
                world_count(),
                inertia_abi::Solve {
                    gather,
                    mass: self.damped_mass,
                    rhs: self.mass_acceleration,
                    output: self.step_acceleration,
                },
                None,
            ),
            &[mass_stage],
        )
    }
}

enum Damping {
    Euler {
        derivative: Kernel,
        diagonal: Kernel,
    },
    Implicitfast(Kernel),
}

impl Damping {
    fn bind(
        source: &Source<'_>,
        module: CUmodule,
        buffers: &Buffers,
        timestep: Arg,
    ) -> Result<Self> {
        use Arg::{Address, Unsigned};
        let linear = source.field::<4>("dof_damping", DOFS)?;
        let polynomial = source.field::<4>("dof_dampingpoly", 2 * DOFS)?;
        if source.words::<1>("implicitfast", 1)?[0][0] != 0 {
            return Ok(Self::Implicitfast(Kernel::linear(
                source,
                module,
                "Agibot089ImplicitfastMass",
                MASS as u32,
                BLOCK,
                vec![
                    timestep,
                    Address(diagonal_dofs(source)?),
                    linear,
                    polynomial,
                    Address(buffers.velocity),
                    Address(buffers.mass_matrix),
                    Address(buffers.damped_mass),
                    Address(buffers.euler_status),
                    Unsigned(worlds()),
                ],
                &[],
            )?));
        }
        let slope = source.output(world_count() * DOFS)?;
        let derivative = Kernel::linear(
            source,
            module,
            "Agibot089EulerDampingDerivative",
            DOFS as u32,
            BLOCK,
            vec![
                linear,
                Unsigned(1),
                polynomial,
                Unsigned(1),
                Address(buffers.velocity),
                Address(slope),
                Address(buffers.euler_status),
                Address(0),
                Unsigned(worlds()),
            ],
            &[],
        )?;
        let diagonal = Kernel::linear(
            source,
            module,
            "Agibot089EulerDampingDiagonal",
            DOFS as u32,
            BLOCK,
            vec![
                timestep,
                Unsigned(1),
                source.field::<4>("mass_rownnz", DOFS)?,
                source.field::<4>("mass_rowadr", DOFS)?,
                Address(slope),
                Address(buffers.damped_mass),
                Address(buffers.euler_status),
                Address(0),
                Unsigned(worlds()),
            ],
            &[0, 1],
        )?;
        Ok(Self::Euler {
            derivative,
            diagonal,
        })
    }

    fn stages(&self, buffers: &Buffers) -> Vec<CudaGraphStage<'_>> {
        match self {
            Self::Implicitfast(mass) => vec![mass.stage()],
            Self::Euler {
                derivative,
                diagonal,
            } => vec![
                derivative.stage(),
                CudaGraphStage::Copy {
                    source: buffers.mass_matrix,
                    destination: buffers.damped_mass,
                    bytes: world_count() * MASS * size_of::<f32>(),
                    predecessors: &[],
                },
                diagonal.stage(),
            ],
        }
    }
}

// The sparse lower triangle stores the diagonal last in each row. All other
// entries have zero velocity derivative for the pinned direct-motor fixture.
fn diagonal_dofs(source: &Source<'_>) -> Result<CUdeviceptr> {
    let offsets = source.words::<4>("mass_rowadr", DOFS)?;
    let widths = source.words::<4>("mass_rownnz", DOFS)?;
    let mut indices = [(-1i32).to_le_bytes(); MASS];
    let mut end = 0;
    for (dof, (offset, width)) in offsets.into_iter().zip(widths).enumerate() {
        let width = u32::from_le_bytes(width) as usize;
        if u32::from_le_bytes(offset) as usize != end || !(1..=dof + 1).contains(&width) {
            return Err("invalid packed inertia row for implicitfast".into());
        }
        end += width;
        *indices.get_mut(end - 1).ok_or("packed inertia overflow")? = (dof as i32).to_le_bytes();
    }
    if end != MASS {
        return Err("incomplete packed inertia for implicitfast".into());
    }
    source.upload(&indices, 0)
}

pub(crate) struct Replay {
    buffers: Buffers,
    damping: Damping,
    damped_solve: Kernel,
    velocity: Kernel,
    position: Kernel,
    time: Kernel,
}

impl Replay {
    pub(crate) fn rollout_fields(&self) -> [CUdeviceptr; 4] {
        [
            self.buffers.time,
            self.buffers.overflow,
            self.buffers.step_acceleration,
            self.buffers.euler_status,
        ]
    }

    pub(crate) fn prepare(
        source: &Source<'_>,
        state: &State,
        acceleration: CUdeviceptr,
        mass_acceleration: CUdeviceptr,
        lanes: Option<CUmodule>,
    ) -> Result<Option<Self>> {
        let Some(pose) = state.pose else {
            return Ok(None);
        };
        Ok(Some(Self::bind(
            source,
            Buffers::new(source, state, acceleration, mass_acceleration, pose)?,
            lanes,
        )?))
    }

    fn bind(source: &Source<'_>, buffers: Buffers, lanes: Option<CUmodule>) -> Result<Self> {
        use Arg::{Address, Boolean, Float32, Unsigned};
        let euler = source.device.load_cubin(&source.root.join("euler.cubin"))?;
        let field = |name, cells| source.field::<4>(name, cells);
        let timestep = field("euler_timestep", 1)?;
        let warn = source.words::<1>("euler_warn_badqacc", 1)?[0][0] != 0;
        let stage = |(module, entry), width, mut arguments: Vec<Arg>, parents: &[usize]| {
            arguments.push(Unsigned(worlds()));
            Kernel::independent(source, module, entry, width, BLOCK, arguments, parents)
        };
        let damping = Damping::bind(source, euler, &buffers, timestep.clone())?;
        let solve_stage = damping.stages(&buffers).len();
        let damped_solve = buffers.bind_damped_solve(source, solve_stage - 1)?;
        let velocity = stage(
            (euler, "Agibot089EulerVelocity"),
            DOFS as u32,
            vec![
                timestep.clone(),
                Unsigned(1),
                Address(buffers.velocity),
                Address(buffers.acceleration),
                Address(buffers.step_acceleration),
                Float32(1.0),
                Boolean(warn),
                Address(buffers.velocity),
                Address(buffers.overflow),
                Address(buffers.euler_status),
                Address(0),
            ],
            &[solve_stage],
        )?;
        let position = stage(
            match lanes {
                Some(module) => (module, "Agibot089LanesPosition"),
                None => (euler, "Agibot089EulerPosition"),
            },
            JOINTS as u32,
            vec![
                timestep.clone(),
                Unsigned(1),
                field("jnt_type", JOINTS)?,
                field("jnt_qposadr", JOINTS)?,
                field("jnt_dofadr", JOINTS)?,
                Address(buffers.position),
                Address(buffers.velocity),
                Float32(1.0),
                Address(buffers.position),
                Address(buffers.euler_status),
                Address(0),
            ],
            &[solve_stage + 1],
        )?;
        let time = stage(
            (euler, "Agibot089EulerTime"),
            1,
            vec![
                timestep,
                Unsigned(1),
                Address(buffers.time),
                Address(buffers.time),
                Address(buffers.euler_status),
                Address(0),
            ],
            &[][..],
        )?;
        Ok(Self {
            buffers,
            damping,
            damped_solve,
            velocity,
            position,
            time,
        })
    }

    pub(crate) fn stages(&self) -> Vec<CudaGraphStage<'_>> {
        let mut stages = self.damping.stages(&self.buffers);
        stages.extend([
            self.damped_solve.stage(),
            self.velocity.stage(),
            self.position.stage(),
            self.time.stage(),
            CudaGraphStage::Copy {
                source: self.buffers.acceleration,
                destination: self.buffers.warmstart,
                bytes: world_count() * DOFS * size_of::<f32>(),
                predecessors: &[],
            },
        ]);
        stages
    }

    pub(crate) fn compare(&self, source: &Source<'_>) -> Result<usize> {
        let mut bytes = vec![0; world_count() * size_of::<i32>()];
        source
            .device
            .copy_bytes_d2h(&mut bytes, self.buffers.euler_status)?;
        if bytes.iter().any(|&byte| byte != 0) {
            return Err("Euler integration reported a generated kernel failure".into());
        }
        let mut total = 0;
        for (field, data, width) in [
            ("euler_damped_mass", self.buffers.damped_mass, MASS),
            (
                "euler_step_acceleration",
                self.buffers.step_acceleration,
                DOFS,
            ),
            ("euler_output_qpos", self.buffers.position, POSITIONS),
            ("euler_output_qvel", self.buffers.velocity, DOFS),
            ("euler_output_time", self.buffers.time, 1),
            ("euler_output_overflow", self.buffers.overflow, 1),
            ("euler_output_qacc_warmstart", self.buffers.warmstart, DOFS),
        ] {
            total += compare(source, field, data, width, |_| width)?;
        }
        let method = match self.damping {
            Damping::Euler { .. } => "Euler",
            Damping::Implicitfast(_) => "implicitfast",
        };
        println!(
            "Newton to {method}: {total} bitwise values across {} captured systems",
            world_count()
        );
        Ok(total)
    }
}
