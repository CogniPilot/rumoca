use super::{Arg, BODIES, BRANCHES, Buffers, DOFS, JOINTS, Kernel, MOTORS, kernel};

fn stage(
    buffers: &Buffers,
    module: &'static str,
    symbol: &'static str,
    rows: usize,
    names: &[&str],
) -> Kernel {
    let arguments = names
        .iter()
        .map(|field| Arg::Address(buffers[field]))
        .collect();
    kernel(buffers.worlds, module, symbol, rows, arguments)
}

pub(super) fn velocity_schedule(buffers: &Buffers) -> [Kernel; 2] {
    let body = |name, rows, fields: &[&str]| stage(buffers, "body", name, rows, fields);
    [
        body("SonicRootVelocity", 6, &["cvel"]),
        body(
            "SonicBranchVelocity",
            BRANCHES,
            &[
                "body_jntnum",
                "body_jntadr",
                "body_dofadr",
                "jnt_type",
                "body_branches",
                "body_branch_start",
                "qvel",
                "cdof",
                "cvel",
                "cdof_dot",
            ],
        ),
    ]
}

pub(super) fn passive_schedule(buffers: &Buffers) -> [Kernel; 3] {
    let body = |name, rows, fields: &[&str]| stage(buffers, "body", name, rows, fields);
    [
        body(
            "SonicJointDamper",
            JOINTS,
            &[
                "jnt_type",
                "jnt_dofadr",
                "dof_damping",
                "dof_dampingpoly",
                "qvel",
                "qfrc_spring",
                "qfrc_damper",
            ],
        ),
        body(
            "SonicGravityForce",
            DOFS,
            &[
                "gravity",
                "body_rootid",
                "body_mass",
                "body_gravcomp",
                "dof_bodyid",
                "body_subtreenum",
                "body_isdofancestor",
                "xipos",
                "subtree_com",
                "cdof",
                "qfrc_gravcomp",
            ],
        ),
        body(
            "SonicPassiveForce",
            DOFS,
            &[
                "jnt_actgravcomp",
                "dof_jntid",
                "qfrc_spring",
                "qfrc_damper",
                "qfrc_gravcomp",
                "qfrc_passive",
            ],
        ),
    ]
}

pub(super) fn bias_schedule(buffers: &Buffers) -> [Kernel; 6] {
    let body = |name, rows, fields: &[&str]| stage(buffers, "body", name, rows, fields);
    [
        body("SonicRootAcceleration", 1, &["gravity", "cacc"]),
        body(
            "SonicBranchAcceleration",
            BRANCHES,
            &[
                "body_parentid",
                "body_dofnum",
                "body_dofadr",
                "body_branches",
                "body_branch_start",
                "qvel",
                "cdof_dot",
                "cacc",
            ],
        ),
        body(
            "SonicBodyWrench",
            BODIES,
            &["cinert", "cvel", "cacc", "cfrc_body"],
        ),
        body(
            "SonicSubtreeWrench",
            BODIES,
            &["body_subtreenum", "cfrc_body", "cfrc_int"],
        ),
        body("SonicWorldWrench", 1, &["body_subtreenum", "cfrc_int"]),
        body(
            "SonicBiasForce",
            DOFS,
            &["dof_bodyid", "cdof", "cfrc_int", "qfrc_bias"],
        ),
    ]
}

pub(super) fn actuator_kinematics(buffers: &Buffers) -> [Kernel; 2] {
    let actuator = |name, rows, fields: &[&str]| stage(buffers, "actuation", name, rows, fields);
    [
        actuator(
            "SonicMotorTransmission",
            MOTORS,
            &[
                "jnt_qposadr",
                "jnt_dofadr",
                "actuator_trnid",
                "actuator_gear",
                "qpos",
                "actuator_length",
                "moment_rownnz",
                "moment_rowadr",
                "moment_colind",
                "actuator_moment",
            ],
        ),
        actuator(
            "SonicMotorVelocity",
            MOTORS,
            &[
                "moment_rownnz",
                "moment_rowadr",
                "moment_colind",
                "actuator_moment",
                "qvel",
                "actuator_velocity",
            ],
        ),
    ]
}

pub(super) fn actuator_force_schedule(buffers: &Buffers) -> [Kernel; 5] {
    let actuator = |name, rows, fields: &[&str]| stage(buffers, "actuation", name, rows, fields);
    [
        actuator(
            "SonicMotorForce",
            MOTORS,
            &[
                "actuator_ctrladr",
                "actuator_gainprm",
                "ctrl",
                "actuator_force",
            ],
        ),
        actuator("SonicClearActuatorForce", DOFS, &["qfrc_actuator"]),
        actuator(
            "SonicScatterActuatorForce",
            MOTORS,
            &[
                "moment_rownnz",
                "moment_rowadr",
                "moment_colind",
                "actuator_moment",
                "actuator_force",
                "qfrc_actuator",
            ],
        ),
        actuator(
            "SonicLimitActuatorForce",
            DOFS,
            &[
                "jnt_actfrclimited",
                "jnt_actgravcomp",
                "jnt_actfrcrange",
                "dof_jntid",
                "qfrc_gravcomp",
                "qfrc_actuator",
            ],
        ),
        actuator(
            "SonicSmoothForce",
            DOFS,
            &[
                "qfrc_passive",
                "qfrc_bias",
                "qfrc_actuator",
                "qfrc_applied",
                "qfrc_smooth",
            ],
        ),
    ]
}
