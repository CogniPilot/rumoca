# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Build the reduced AgiBot scene for a separately identified NablaPO HOI port.

Use NablaPO's scene skeleton to retain its task-specific sensor names,
floor, object and explicit contact semantics. Replace the complete moving
plant using the same MJCF reduction and contact proxies as Rumoca.
"""

import json
from pathlib import Path
import re
from types import SimpleNamespace
import xml.etree.ElementTree as ET

import mujoco as mj
import numpy as np
from nablaengine.envs import convert
from nablaengine.model.capability import check_forest
from nablapo.tasks.hoi import scene
from nablapo.tasks.tracking.task import scene_path

ENTITIES = Path(__file__).resolve().parents[6] / "modelica/packs/RumPakStd/Entities"
GAIN_FILE = ENTITIES / "AgibotA3Ultra/SonicActuators.mo"
LAYOUT_FILE = ENTITIES / "UnitreeG1/Data.mo"


def literals(path):
    """Read only the explicit numeric array declarations of the pinned inputs."""
    pattern = r"constant\s+(?:Real|Integer)\s+(\w+)\[[0-9,]+\]\s*=\s*({[0-9{},.eE+\-\s]+})"
    values = {}
    for name, literal in re.findall(pattern, path.read_text()):
        if name in values:
            raise ValueError(f"ambiguous literal {name} in {path}")
        values[name] = np.asarray(json.loads(literal.replace("{", "[").replace("}", "]")))
    return SimpleNamespace(**values)


def num(values):
    return " ".join(format(float(x), ".17g") for x in values)


def precise_xml(spec, source, plant):
    # MjSpec.to_xml prints six significant digits. Preserve full precision
    # for especially sensitive inertials, transforms and sole primitives.
    tree = ET.fromstring(spec.to_xml())
    bodies = tree.findall(".//worldbody//body")
    if len(bodies) != 31:
        raise ValueError("unexpected box scene layout")
    for i, body in enumerate(bodies[:30]):
        if body.attrib["name"] != source.body(i + 1).name:
            raise ValueError("body order changed in serialization")
        body.find("inertial").attrib.update(
            pos=num(plant.center[i]), quat=num(plant.inertiaOrientation[i]),
            mass=num([plant.bodyMass[i]]), diaginertia=num(plant.principal[i]))
        if i:
            body.attrib.update(pos=num(plant.offset[i - 1]), quat=num(plant.mountOrientation[i - 1]))
    for i, half in enumerate(plant.geomHalfLength):
        name = source.geom(i + 1).name
        size = [plant.radius[i], half] if half > 0 else [plant.radius[i]]
        tree.find(f".//worldbody//geom[@name='{name}']").attrib.update(
            pos=num(plant.geomCenter[i]), quat=num(plant.geomOrientation[i]), size=num(size))
    return ET.tostring(tree, encoding="unicode")


def adapt_spec(spec, source, plant, kp, kd):
    spec.modelname = "agibot_a3_ultra_p1_hoi"
    for i, mass in enumerate(plant.bodyMass):
        body = spec.body(source.body(i + 1).name)
        body.explicitinertial = True
        body.fullinertia = [float("nan")] * 6
        body.mass, body.ipos = mass, plant.center[i]
        body.iquat, body.inertia = plant.inertiaOrientation[i], plant.principal[i]
        if i == 0:
            body.pos = (0, 0, 1.08)
            continue
        j = i - 1
        body.pos, body.quat = plant.offset[j], plant.mountOrientation[j]
        joint = spec.joint(source.joint(i).name)
        joint.axis, joint.range = plant.axis[j], plant.jointRange[j]
        joint.damping, joint.armature = [plant.damping[j], 0.0, 0.0], plant.armature[j]
        joint.actfrcrange = (-plant.effortLimit[j], plant.effortLimit[j])
        motor = spec.actuators[j]
        motor.ctrlrange = plant.jointRange[j]
        motor.gainprm[0], motor.biasprm[1:3] = kp[j], (-kp[j], -kd[j])
    for i, half in enumerate(plant.geomHalfLength):
        geom = spec.geom(source.geom(i + 1).name)
        geom.type = mj.mjtGeom.mjGEOM_CAPSULE if half > 0 else mj.mjtGeom.mjGEOM_SPHERE
        geom.size = (plant.radius[i], half, 0)
        geom.pos, geom.quat = plant.geomCenter[i], plant.geomOrientation[i]
        geom.fromto = [float("nan")] * 6
    spec.compile()
    return precise_xml(spec, source, plant)


def compare(model, plant, layout, kp, kd):
    m = model.model
    if (m.nbody, m.ngeom, m.npair, m.nu, m.nq, m.nv) != (32, 35, 536, 29, 43, 41):
        raise ValueError("unexpected A3 scene dimensions")
    np.testing.assert_array_equal(m.body_parentid[1:-1], layout.parent)
    np.testing.assert_array_equal(m.geom_bodyid[1:-1], layout.body)
    np.testing.assert_array_equal(np.bincount(model.pair_source()), [469, 33, 1, 33])
    pairs = np.sort(np.stack([m.pair_geom1, m.pair_geom2], 1), axis=1)
    actual = {tuple(x): d for x, d in zip(pairs, m.pair_dim, strict=True) if 34 not in x}
    expected = {tuple(sorted(x)): d for x, d in zip(layout.pair, layout.contactDimension, strict=True)}
    if actual != expected:
        raise ValueError("wrong robot/floor pair table")
    slots = [
        (m.body_mass[1:-1], plant.bodyMass), (m.body_ipos[1:-1], plant.center),
        (m.body_inertia[1:-1], plant.principal), (m.body_iquat[1:-1], plant.inertiaOrientation),
        (m.body_pos[2:-1], plant.offset), (m.body_quat[2:-1], plant.mountOrientation),
        (m.body_invweight0[1:-1, 0], plant.bodyInvWeight),
        (m.dof_invweight0[6:35], plant.hingeInvWeight),
        (m.jnt_axis[1:30], plant.axis), (m.jnt_range[1:30], plant.jointRange),
        (m.jnt_actfrcrange[1:30, 1], plant.effortLimit),
        (m.dof_damping[6:35], plant.damping), (m.dof_armature[6:35], plant.armature),
        (m.actuator_gainprm[:, 0], kp), (-m.actuator_biasprm[:, 1], kp),
        (-m.actuator_biasprm[:, 2], kd), (m.actuator_ctrlrange, plant.jointRange),
        (m.geom_pos[1:-1], plant.geomCenter), (m.geom_quat[1:-1], plant.geomOrientation),
        (m.geom_size[1:-1, 0], plant.radius), (m.geom_size[1:-1, 1], plant.geomHalfLength),
    ]
    for got, want in slots:
        np.testing.assert_array_equal(got.astype("<f4"), want.astype("<f4"))
    report = check_forest(m)
    if not report.ok():
        raise ValueError(f"unsupported A3 forest: {report.errors()}")


def build(folder, cfg):
    plant = literals(folder / "A3CarryPlant.mo")
    gains = literals(GAIN_FILE)
    layout = literals(LAYOUT_FILE)
    # SONIC uses waist, arms, legs. The carry ABI puts both legs first.
    kp, kd = (np.roll(x, 12) for x in (gains.stiffness, gains.damping))
    spec = scene.build_spec(scene_path(), **scene.scene_options(cfg))
    base = spec.compile()
    xml = adapt_spec(spec, base, plant, kp, kd)
    converted = convert.to_engine(xml)
    if converted.notes:
        raise ValueError(f"unexpected conversion adjustments: {converted.notes}")
    pair = scene.Scene(converted.model, converted.original, xml)
    pair.model.opt.iterations = pair.mc.opt.iterations = int(cfg.solver_iterations)
    compare(pair, plant, layout, kp, kd)
    return pair, plant.neutral
