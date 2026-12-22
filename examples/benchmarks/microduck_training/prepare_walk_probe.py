"""Extract the pinned walking rig and a reference force-driven flight step."""

import argparse
import json
import os
from pathlib import Path

os.environ["MUJOCO_GL"] = "disable"
import mujoco
import numpy as np


def modelica(value):
    if np.ndim(value) == 0:
        return repr(float(value))
    return "{" + ", ".join(modelica(element) for element in value) + "}"


def local_frame_dynamics(dt, gravity, articulated):
    mass_variable = "" if articulated else "  Real localMass[21,21];\n"
    acceleration = (
        "localAcceleration = Rumoca.MultiBodyLie.ArticulatedBody.acceleration" if articulated else
        "(localMass,,localAcceleration) = Rumoca.MultiBodyLie.Math.floatingTreeDynamics"
    )
    return f"""  Real worldToRoot[3,3];
  Real rootLinearVelocity[3];
{mass_variable}  Real localAcceleration[21];
""", f"""  worldToRoot = Rumoca.MultiBodyLie.Math.quaternionToT(q[4:7]);
  rootLinearVelocity = worldToRoot*v[1:3];
  {acceleration}(
    A.parent,rig.mountPosition,rig.mountRotation,rig.axis,q[8:22],
    cat(1,v[4:6],rootLinearVelocity,v[7:21]),rig.spatialInertia,rig.armature,
    worldToRoot*{gravity},cat(1,effort[4:6],worldToRoot*effort[1:3],effort[7:21]));
  vNext = v+{dt!r}*cat(1,transpose(worldToRoot)*(localAcceleration[4:6]+cross(v[4:6],rootLinearVelocity)),
    localAcceleration[1:3],localAcceleration[7:21]);"""


def warp_dynamics(model, body_ids, dt, gravity):
    def with_world(values):
        return modelica(np.concatenate((values[:1] * 0, values[body_ids])))

    declarations = f"""  import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;
  import Position = Rumoca.Benchmarks.MuJoCo.Examples.WarpPositionEulerCuda;
  import Frames = Rumoca.Benchmarks.MuJoCo.Examples.WarpFrameEulerCuda;
  import Rigid = Rumoca.Benchmarks.MuJoCo.Warp.RigidBody;
  function reciprocalRoot
    input Real pivot;
    output Real inverseRoot;
  algorithm
    inverseRoot := 1/sqrt(pivot);
  end reciprocalRoot;
  package Factor
    extends Rumoca.Benchmarks.MuJoCo.Warp.Cholesky(
      redeclare function inverseSquareRoot = reciprocalRoot);
  end Factor;
  parameter Real localPosition[17,3] = {with_world(model.body_pos)};
  parameter Real localOrientation[17,4] = {modelica(np.vstack(([1, 0, 0, 0], model.body_quat[body_ids])))};
  parameter Real localCenter[17,3] = {with_world(model.body_ipos)};
  parameter Real localPrincipal[17,4] = {modelica(np.vstack(([1, 0, 0, 0], model.body_iquat[body_ids])))};
  parameter Real bodyMass[17] = {with_world(model.body_mass)};
  parameter Real subtreeMass[17] = {modelica(model.body_subtreemass[[0, *body_ids]])};
  parameter Real principalInertia[17,3] = {with_world(model.body_inertia)};
  Real bodyPosition[17,3], bodyOrientation[17,4], inertialPosition[17,3], inertialOrientation[17,4];
  Real center[17,3];
  Real anchor[16,3], axis[16,3], axes[21,6], inertias[17,10];
  Real bodyVelocity[17,6], axisRate[21,6], biasAcceleration[17,6], biasWrench[17,6];
  Real packedMass[156], gravityBias[21], acceleration[21];
  Real upper[21,21];
"""
    equations = f"""  (bodyPosition,bodyOrientation,anchor,axis,inertialPosition,inertialOrientation) = Position.evaluateFrames(
    localPosition,localOrientation,localCenter,localPrincipal,zeros(16,3),{modelica(model.jnt_axis)},
    {modelica(model.qpos0)},q);
  (center,axes,inertias) = Frames.evaluateSpatial(inertialPosition,inertialOrientation,
    bodyOrientation,anchor,axis,bodyMass,subtreeMass,principalInertia);
  (bodyVelocity,axisRate) = Rigid.velocityKinematics(axes,v,Layout.bodyParent,
    Layout.bodyFirstJoint,Layout.bodyJointCount,Layout.jointType,Layout.velocityStart);
  biasAcceleration = Rigid.bodyBiasAcceleration(axisRate,v,Layout.bodyParent,
    Layout.bodyFirstAxis,Layout.bodyAxisCount,{gravity});
  biasWrench = Rigid.bodyBiasWrench(inertias,bodyVelocity,biasAcceleration);
  gravityBias = Rigid.generalizedBias(biasWrench,Layout.subtreeSize,axes,Layout.axisBody);
  packedMass = Rigid.packedInertia(inertias,Layout.subtreeSize,axes,Layout.axisBody,
    {modelica(model.dof_armature)},Layout.packedStart,Layout.massColumn);
  upper = Factor.factor(Rigid.upperInertia(packedMass,Layout.massRow,Layout.massColumn,21));
  acceleration = Factor.solveFactored(upper,effort-gravityBias);
  vNext = v + {dt!r}*acceleration;"""
    return declarations, equations


def inertia_equations(dt, gravity, storage, packed, direct_packed):
    if direct_packed:
        return f"""  Real packedMass[A.inertiaEntries];
  Real bodyRotation[A.bodies,3,3];
  Real jointAxis[A.hinges,3];
  constant Integer inertiaRow[A.inertiaEntries] =
    Rumoca.MultiBodyLie.TreeInertia.rowIndices(A.inertiaRowStart,A.inertiaEntries);
""", f"""  (bodyPosition,bodyRotation,jointAxis) = A.pose(rig,q);
  (packedMass,bias) = Rumoca.MultiBodyLie.CenterOfMassFrame.packedMassAndBias(
    A.parent,bodyPosition,bodyRotation,jointAxis,rig.spatialInertia,
    rig.armature,v,{gravity},inertiaRow,A.inertiaColumn);
  vNext = Rumoca.MultiBodyLie.Integration.packedDampedVelocity(
    packedMass,v,A.inertiaRowStart,A.inertiaColumn,effort-bias,zeros(21),{dt!r});"""
    if packed:
        velocity_step = f"""Rumoca.MultiBodyLie.Integration.dampedTreeVelocity(
    mass, Rumoca.MultiBodyLie.TreeInertia.packLower(mass,A.inertiaRowStart,A.inertiaColumn),
    A.inertiaRowStart,A.inertiaColumn,v,effort-bias,zeros(21),{dt!r})"""
    else:
        velocity_step = f"""Rumoca.MultiBodyLie.Integration.dampedVelocity(
    mass,v,effort-bias,zeros(21),{dt!r})"""
    return f"  {storage}Real mass[21,21];\n", f"""  (mass,bias,,bodyPosition,,,) = A.motionSystem(
    rig,q,v,zeros(15),true,zeros(15),{gravity},false,false);
  vNext = {velocity_step};"""


def probe(recording, out, dynamic, packed, direct_packed, dynamics):
    model = mujoco.MjModel.from_binary_path(str(recording / "scene.mjb"))
    if (model.nq, model.nv, model.njnt) != (22, 21, 16):
        raise ValueError("Expected the floating-base walking rig with 15 hinges")
    body_ids = [int(body) for body in model.jnt_bodyid]
    body_number = {0: 0, **{body: index + 1 for index, body in enumerate(body_ids)}}
    parents = [body_number[int(model.body_parentid[body])] for body in body_ids]
    if parents != [0, 1, 2, 3, 4, 5, 1, 7, 8, 9, 10, 1, 12, 13, 14, 15]:
        raise ValueError("The pinned joint tree differs from the Modelica walking rig")
    if np.any(model.jnt_pos) or not np.allclose(model.qpos0[7:], 0.0):
        raise ValueError("The native rig requires zero hinge anchors and reference angles")
    nonrig = set(range(1, model.nbody)) - set(body_ids)
    if any(model.body_mass[index] != 0.0 for index in nonrig):
        raise ValueError("The scene has additional massive rigid bodies")

    first = json.loads((recording / "index.jsonl").read_text().splitlines()[0])
    with (recording / "frames.npy").open("rb") as stream:
        stream.seek(first["offset"])
        frame = np.load(stream, allow_pickle=False)[0, 0].astype(np.float64)

    data = mujoco.MjData(model)
    data.qpos[:] = frame[:22]
    data.qvel[:] = frame[22:43]
    mujoco.mj_forward(model, data)
    dense = np.empty((21, 21))
    mujoco.mj_fullM(model, data, dense)
    bias = data.qfrc_bias.copy()
    body_position = data.xpos[body_ids].copy()
    if np.any(model.dof_damping) or np.any(model.dof_frictionloss) or np.any(model.jnt_stiffness):
        raise ValueError("The flight probe expects zero nominal passive joint forces")
    # Apply prescribed joint effort to both simulators in this isolated step.
    # Keep actuator, contact, and limit behavior outside the probe.
    effort = np.r_[np.zeros(6), np.linspace(-0.02, 0.02, 15)]
    q = data.qpos.copy()
    v = data.qvel.copy()
    data.qfrc_applied[:] = effort
    model.opt.disableflags |= (
        mujoco.mjtDisableBit.mjDSBL_CONSTRAINT | mujoco.mjtDisableBit.mjDSBL_ACTUATION
    )
    mujoco.mj_step(model, data)

    entries = ",\n    ".join(
        f"Rumoca.MultiBodyLie.Math.principalSpatialInertia({float(model.body_mass[body])!r}, "
        f"{modelica(model.body_ipos[body])}, {modelica(model.body_iquat[body])}, {modelica(model.body_inertia[body])})"
        for body in body_ids
    )
    initial_values = "\n  ".join(
        f"{'input' if dynamic else 'parameter'} Real {name}[{len(value)}] = {modelica(value)};"
        for name, value in (("q", q), ("v", v), ("effort", effort))
    )
    storage = "" if dynamic else "output "
    dt = float(model.opt.timestep)
    gravity = modelica(model.opt.gravity)
    common_variables = f"  {storage}Real bias[21];\n  {storage}Real bodyPosition[16,3];\n"
    if dynamics in ("local-frame", "articulated-body"):
        inertia_variables, inertia = local_frame_dynamics(dt, gravity, dynamics == "articulated-body")
    elif dynamics == "warp":
        inertia_variables, inertia = warp_dynamics(model, body_ids, dt, gravity)
    else:
        inertia_variables, inertia = inertia_equations(dt, gravity, storage, packed, direct_packed)
        inertia_variables += common_variables
    source = f"""model PollenWalkInertiaProbe
  import A = RumPakStd.Entities.Humanoid.Microduck.ArticulatedMechanics;
  import Quat = Rumoca.LieGroups.SO3.Quat;
  {initial_values}
  constant Real mountingOrientation[15,4] = {modelica(model.body_quat[body_ids[1:]])};
  parameter A.Geometry rig = A.Geometry(0.03,
    {modelica(model.body_pos[body_ids[1:]])},
    {{Quat.to_DCM(mountingOrientation[i,:]) for i in 1:15}},
    {modelica(model.jnt_axis[1:])},
    {modelica(model.dof_armature[6:])},
    {{{entries}}});
{inertia_variables.rstrip()}
  output Real qNext[22];
  output Real vNext[21];
  Real clockState(start=0, fixed=true);
equation
  der(clockState) = 1;
{inertia}
  qNext = Rumoca.MultiBodyLie.Integration.floatingPositionStep(
    q,vNext,{dt!r});
end PollenWalkInertiaProbe;
"""
    out.mkdir()
    (out / "PollenWalkInertiaProbe.mo").write_text(source)
    reference = {
        "mass": dense.tolist(),
        "bias": bias.tolist(),
        "body_position": body_position.tolist(),
        "q_start": q.tolist(),
        "v_start": v.tolist(),
        "effort": effort.tolist(),
        "q_next": data.qpos.tolist(),
        "v_next": data.qvel.tolist(),
        "joint_names": [model.joint(i).name for i in range(model.njnt)],
        "physics_timestep": model.opt.timestep,
        "mujoco_integrator": mujoco.mjtIntegrator(model.opt.integrator).name,
        "contact_geoms": int(np.count_nonzero(model.geom_contype | model.geom_conaffinity)),
        "dynamics": dynamics,
    }
    (out / "mujoco.json").write_text(json.dumps(reference, indent=2, allow_nan=False) + "\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("rollout", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--dynamic", action="store_true", help="expose position, velocity and effort inputs")
    inertia = parser.add_mutually_exclusive_group()
    inertia.add_argument("--packed", action="store_true", help="pack the assembled inertia before the tree solve")
    inertia.add_argument("--direct-packed", action="store_true", help="assemble and solve the inertia in packed storage")
    inertia.add_argument("--dynamics", choices=("local-frame", "articulated-body", "warp"),
                         help="choose the dense local-frame, articulated-body or Warp-style equations")
    args = parser.parse_args()
    probe(args.rollout, args.output, args.dynamic, args.packed, args.direct_packed, args.dynamics or "center-of-mass")
