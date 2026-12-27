# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Independent checks on traces from cargo xtask verify robot-import."""

import csv
import math
import sys
from pathlib import Path

import mujoco
import sdformat


def initial(directory, name):
    with (directory / f"{name}.csv").open(newline="") as stream:
        first = next(csv.DictReader(stream))
    if float(first["time"]) != 0:
        raise ValueError(f"{name} must include the initial sample")
    return {k: float(v) for k, v in first.items() if k.startswith("system.")}


def compare(row, pairs):
    worst = 0.0
    for field, expected in pairs.items():
        got = row[f"system.{field}"]
        if not math.isclose(got, expected, rel_tol=1e-10, abs_tol=1e-10):
            raise ValueError(f"{field} was {got}, reference {expected}")
        worst = max(worst, abs(got - expected))
    print(f"{len(pairs)} values compared, maximum absolute difference {worst:.3g}")


def joint(anchor, axis):
    return {
        **{f"bodyPosition[2,{i+1}]": anchor[i] for i in range(3)},
        **{f"jointAxis[1,{i+1}]": axis[i] for i in range(3)},
    }


def check_mjcf(directory, root):
    xml = root / "crates/rumoca-import-mjcf/tests/fixtures/arm.xml"
    m = mujoco.MjModel.from_xml_path(str(xml))
    d = mujoco.MjData(m)
    mujoco.mj_resetDataKeyframe(m, d, m.key("home").id)
    mujoco.mj_forward(m, d)
    print(f"MuJoCo {mujoco.__version__} forward dynamics")
    compare(initial(directory, "MjArm"), {
        **joint(d.xanchor[0], d.xaxis[0]),
        "position[8]": d.qpos[0],
        "velocity[7]": d.qvel[0],
        "acceleration[7]": d.qacc[0],
        "drive1.effort": d.qfrc_actuator[0],
    })


def check_sdf(directory, root):
    path = root / "crates/rumoca-import-sdf/tests/fixtures/arm.sdf"
    document = sdformat.Root()
    document.load(str(path))
    model = document.model()
    elbow = model.joint_by_name("elbow")
    base = model.raw_pose()
    anchor = base * elbow.semantic_pose().resolve("__model__")
    axis = base.rot().rotate_vector(elbow.axis(0).resolve_xyz("__model__"))
    print("Gazebo SDFormat joint frame and axis")
    compare(initial(directory, "SdfArm"), joint(anchor.pos(), axis))


if __name__ == "__main__":
    out, repo = map(Path, sys.argv[1:])
    check_mjcf(out, repo)
    check_sdf(out, repo)
