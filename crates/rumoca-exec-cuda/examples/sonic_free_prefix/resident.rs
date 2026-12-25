//! Resident CUDA stage bindings shared by the AgiBot parity replays.

use rumoca_exec_cuda::{CUdeviceptr, CudaDriver, CudaKernelArgument as Arg};
use std::{collections::BTreeMap, fs, ops::Index, path::Path};

use super::{Layout, Result, WORD, warp_abi};

#[path = "resident/collision.rs"]
pub(crate) mod collision;

#[path = "resident/forces.rs"]
mod forces;
use forces::{
    actuator_force_schedule, actuator_kinematics, bias_schedule, passive_schedule,
    velocity_schedule,
};

pub(super) const BODIES: usize = 47;
pub(super) const JOINTS: usize = 44;
pub(super) const DOFS: usize = 61;
pub(super) const QPOS: usize = 68;
pub(super) const MASS_ENTRIES: usize = 654;
const BRANCHES: usize = 11;
pub(super) const BRANCH_ENTRIES: usize = 84;
const BLOCK: u32 = 256;

#[derive(Clone)]
pub(super) struct Buffers {
    pub(super) worlds: usize,
    pub(super) fields: BTreeMap<&'static str, CUdeviceptr>,
}

impl Buffers {
    pub(super) fn bind(&mut self, field: &'static str, address: CUdeviceptr) -> Result<()> {
        if self.fields.contains_key(field) {
            return Err(format!("duplicate SONIC 089 resident buffer {field}").into());
        }
        self.fields.insert(field, address);
        Ok(())
    }

    pub(super) fn new(worlds: usize) -> Self {
        Self {
            worlds,
            fields: BTreeMap::new(),
        }
    }
}

impl Index<&str> for Buffers {
    type Output = CUdeviceptr;

    fn index(&self, field: &str) -> &Self::Output {
        &self.fields[field]
    }
}

pub(super) const CONSTANTS: &[(&str, usize)] = &[
    ("qpos0", QPOS),
    ("body_parentid", BODIES),
    ("body_jntnum", BODIES),
    ("body_jntadr", BODIES),
    ("body_rootid", BODIES),
    ("body_mass", BODIES),
    ("body_subtreemass", BODIES),
    ("body_subtreenum", BODIES),
    ("body_pos", BODIES * 3),
    ("body_quat", BODIES * 4),
    ("body_ipos", BODIES * 3),
    ("body_iquat", BODIES * 4),
    ("body_inertia", BODIES * 3),
    ("jnt_type", JOINTS),
    ("jnt_qposadr", JOINTS),
    ("jnt_dofadr", JOINTS),
    ("jnt_bodyid", JOINTS),
    ("jnt_pos", JOINTS * 3),
    ("jnt_axis", JOINTS * 3),
    ("body_branches", BRANCH_ENTRIES),
    ("body_branch_start", BRANCHES + 1),
    ("dof_bodyid", DOFS),
    ("dof_parentid", DOFS),
    ("dof_armature", DOFS),
    ("M_rownnz", DOFS),
    ("M_rowadr", DOFS),
];

pub(super) const STATE: &[(&str, usize)] = &[
    ("qpos", QPOS),
    ("xpos", BODIES * 3),
    ("xquat", BODIES * 4),
    ("xanchor", JOINTS * 3),
    ("xaxis", JOINTS * 3),
    ("xipos", BODIES * 3),
    ("xiquat", BODIES * 4),
    ("subtree_com", BODIES * 3),
    ("cinert", BODIES * 10),
    ("cdof", DOFS * 6),
    ("crb", BODIES * 10),
    ("M", MASS_ENTRIES),
];

pub(super) struct Kernel {
    pub(super) module: &'static str,
    pub(super) symbol: &'static str,
    pub(super) grid: u32,
    pub(super) block: u32,
    pub(super) shared_bytes: u32,
    pub(super) arguments: Vec<Arg>,
}

pub(super) fn kernel(
    worlds: usize,
    module: &'static str,
    symbol: &'static str,
    rows: usize,
    mut arguments: Vec<Arg>,
) -> Kernel {
    arguments.push(Arg::Unsigned(worlds as u32));
    Kernel {
        module,
        symbol,
        grid: ((worlds * rows) as u32).div_ceil(BLOCK),
        block: BLOCK,
        shared_bytes: 0,
        arguments,
    }
}

fn frame_schedule(buffers: &Buffers) -> [Kernel; 4] {
    let p = |field| Arg::Address(buffers[field]);
    let d = Arg::Size;
    let u = |count| Arg::Unsigned(count as u32);
    [
        kernel(
            buffers.worlds,
            "kinematics",
            "Agibot089ResidentKinematics",
            BRANCHES,
            vec![
                p("qpos0"),
                p("body_parentid"),
                p("body_jntnum"),
                p("body_jntadr"),
                p("body_pos"),
                p("body_quat"),
                p("jnt_type"),
                p("jnt_qposadr"),
                p("jnt_pos"),
                p("jnt_axis"),
                p("body_branches"),
                p("body_branch_start"),
                p("qpos"),
                p("xpos"),
                p("xquat"),
                p("xanchor"),
                p("xaxis"),
            ],
        ),
        kernel(
            buffers.worlds,
            "inertial",
            "RumocaResidentInertialFrame",
            BODIES,
            vec![
                p("body_ipos"),
                u(1),
                p("body_iquat"),
                u(1),
                p("xpos"),
                p("xquat"),
                p("xipos"),
                p("xiquat"),
                u(BODIES),
            ],
        ),
        kernel(
            buffers.worlds,
            "center",
            "Agibot089SubtreeCenters",
            BODIES,
            vec![
                p("body_mass"),
                p("body_subtreemass"),
                p("body_subtreenum"),
                p("xipos"),
                p("subtree_com"),
                d(BODIES * 3),
                d(3),
            ],
        ),
        kernel(
            buffers.worlds,
            "center",
            "Agibot089WorldCenter",
            1,
            vec![
                p("body_mass"),
                p("body_subtreemass"),
                p("body_subtreenum"),
                p("xipos"),
                p("subtree_com"),
                p("subtree_com"),
                d(BODIES * 3),
            ],
        ),
    ]
}

fn mass_schedule(buffers: &Buffers) -> [Kernel; 4] {
    let p = |field| Arg::Address(buffers[field]);
    let d = Arg::Size;
    [
        kernel(
            buffers.worlds,
            "center",
            "Agibot089BodyInertias",
            BODIES,
            vec![
                p("body_rootid"),
                p("body_mass"),
                p("body_inertia"),
                p("xipos"),
                p("xiquat"),
                p("subtree_com"),
                p("cinert"),
                d(BODIES * 3),
                d(3),
                d(BODIES * 4),
                d(4),
            ],
        ),
        kernel(
            buffers.worlds,
            "center",
            "Agibot089MotionAxes",
            JOINTS,
            vec![
                p("body_rootid"),
                p("jnt_type"),
                p("jnt_dofadr"),
                p("jnt_bodyid"),
                p("xquat"),
                p("xanchor"),
                p("xaxis"),
                p("subtree_com"),
                p("cdof"),
            ],
        ),
        kernel(
            buffers.worlds,
            "mass",
            "Agibot089CompositeInertia",
            BODIES,
            vec![p("body_subtreenum"), p("cinert"), p("crb")],
        ),
        kernel(
            buffers.worlds,
            "mass",
            "Agibot089SparseMass",
            DOFS,
            vec![
                p("dof_bodyid"),
                p("dof_parentid"),
                p("dof_armature"),
                p("M_rownnz"),
                p("M_rowadr"),
                p("cdof"),
                p("crb"),
                p("M"),
            ],
        ),
    ]
}

pub(super) const MOTORS: usize = 31;
const PADDED_DOFS: usize = 64;
pub(super) const FORCE_CONSTANTS: Layout = &[
    ("body_dofadr", BODIES),
    ("body_dofnum", BODIES),
    ("body_gravcomp", BODIES),
    ("body_isdofancestor", BODIES * PADDED_DOFS),
    ("dof_damping", DOFS),
    ("dof_dampingpoly", DOFS * 2),
    ("dof_jntid", DOFS),
    ("jnt_actgravcomp", JOINTS),
    ("jnt_actfrclimited", JOINTS),
    ("jnt_actfrcrange", JOINTS * 2),
    ("actuator_ctrladr", MOTORS),
    ("actuator_gainprm", MOTORS * 10),
    ("actuator_gear", MOTORS * 6),
    ("actuator_trnid", MOTORS * 2),
    ("gravity", 3),
];
pub(super) const FORCE_OUTPUTS: Layout = &[
    ("cvel", BODIES * 6),
    ("cdof_dot", DOFS * 6),
    ("cacc", BODIES * 6),
    ("cfrc_int", BODIES * 6),
    ("qfrc_bias", DOFS),
    ("qfrc_spring", DOFS),
    ("qfrc_damper", DOFS),
    ("qfrc_gravcomp", DOFS),
    ("qfrc_passive", DOFS),
    ("actuator_length", MOTORS),
    ("actuator_moment", MOTORS),
    ("actuator_velocity", MOTORS),
    ("actuator_force", MOTORS),
    ("qfrc_actuator", DOFS),
    ("qfrc_smooth", DOFS),
    ("moment_rownnz", MOTORS),
    ("moment_rowadr", MOTORS),
    ("moment_colind", MOTORS),
];

pub(super) const FORCE_SCRATCH: Layout = &[("cfrc_body", BODIES * 6)];

/// The full step interleaves geometry, collision and constraint construction
/// between these four groups. The free-motion replay runs them consecutively.
pub(super) fn prepare_kernels(buffers: &Buffers, with_forces: bool) -> [Vec<Kernel>; 4] {
    let [branches, frames, centers, world] = frame_schedule(buffers);
    let [inertias, axes, composite, matrix] = mass_schedule(buffers);
    let mut velocity = Vec::new();
    let mut forces = vec![composite, matrix];
    if with_forces {
        velocity.extend(velocity_schedule(buffers));
        forces.extend(actuator_kinematics(buffers));
        forces.extend(passive_schedule(buffers));
        forces.extend(bias_schedule(buffers));
        forces.extend(actuator_force_schedule(buffers));
    }
    [
        vec![branches, frames],
        vec![centers, world, inertias, axes],
        velocity,
        forces,
    ]
}

pub(super) fn load_constants(
    driver: &CudaDriver,
    root: &Path,
    layout: &[(&'static str, usize)],
    buffers: &mut Buffers,
) -> Result<()> {
    for &(field, cells) in layout {
        let bytes = fs::read(root.join(format!("{field}.bin")))?;
        if bytes.len() != cells * WORD {
            return Err(format!("unexpected byte count for {field}").into());
        }
        upload_initial_buffer(driver, buffers, field, &bytes)?;
    }
    Ok(())
}

pub(super) fn init_state(
    driver: &CudaDriver,
    layout: impl IntoIterator<Item = &'static (&'static str, usize)>,
    buffers: &mut Buffers,
) -> Result<()> {
    for &(field, cells) in layout {
        let mut bytes = vec![0; buffers.worlds * cells * WORD];
        if field == "xquat" {
            for world in bytes.chunks_exact_mut(cells * WORD) {
                world[..WORD].copy_from_slice(&1.0_f32.to_le_bytes());
            }
        }
        upload_initial_buffer(driver, buffers, field, &bytes)?;
    }
    Ok(())
}

pub(super) fn upload_initial_buffer(
    driver: &CudaDriver,
    buffers: &mut Buffers,
    field: &'static str,
    bytes: &[u8],
) -> Result<()> {
    let pointer = driver.alloc_bytes(bytes.len())?;
    driver.copy_bytes_h2d(pointer, bytes)?;
    buffers.bind(field, pointer)
}
