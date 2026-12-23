"""Verify the Modelica world frames at Warp's world-by-branch launch geometry."""

import argparse
from contextlib import contextmanager
import hashlib
import json
from pathlib import Path
from unittest.mock import patch

from mujoco_warp._src import smooth
import mujoco_warp as mjw
import numpy as np
import warp as wp

from cuda_replay import ClockSolver, export_cuda, slot_range
from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

FIXTURE = "Agibot089KinematicBranch"
BRANCHES = 11
BODIES = 12  # Longest branch plus the world body.
JOINTS = 44
POSITIONS = 68


@wp.kernel(enable_backward=False)
def copy_pose(q: wp.array2d[float], branch_count: int, offset: int, p: wp.array2d[wp.float64]):
    lane, axis = wp.tid()
    p[lane, offset + axis] = wp.float64(q[lane // branch_count, axis])


@wp.kernel(enable_backward=False)
def publish_frames(
    p: wp.array2d[wp.float64], owner: wp.array[int], position_offset: int, orientation_offset: int,
    position: wp.array2d[wp.vec3], orientation: wp.array2d[wp.quat],
):
    world, body = wp.tid()
    source = owner[body]
    lane = world * BRANCHES + source // BODIES
    row = source % BODIES
    if body != 0:
        xyz = position_offset + 3 * row
        quat = orientation_offset + 4 * row
        position[world, body] = wp.vec3(
            wp.float32(p[lane, xyz]), wp.float32(p[lane, xyz + 1]), wp.float32(p[lane, xyz + 2]),
        )
        orientation[world, body] = wp.quat(
            wp.float32(p[lane, quat]), wp.float32(p[lane, quat + 1]),
            wp.float32(p[lane, quat + 2]), wp.float32(p[lane, quat + 3]),
        )


@wp.kernel(enable_backward=False)
def publish_axes(
    p: wp.array2d[wp.float64], owner: wp.array[int], anchor_offset: int, axis_offset: int,
    anchor: wp.array2d[wp.vec3], axis: wp.array2d[wp.vec3],
):
    world, joint = wp.tid()
    lane = world * BRANCHES + owner[joint]
    position = anchor_offset + 3 * joint
    direction = axis_offset + 3 * joint
    anchor[world, joint] = wp.vec3(
        wp.float32(p[lane, position]), wp.float32(p[lane, position + 1]), wp.float32(p[lane, position + 2]),
    )
    axis[world, joint] = wp.vec3(
        wp.float32(p[lane, direction]), wp.float32(p[lane, direction + 1]), wp.float32(p[lane, direction + 2]),
    )


def branches(gpu_model, model):
    if model.nmocap or np.any(model.body_jntnum > 1):
        raise RuntimeError("Expected SONIC 089 branches with at most one joint per body")
    starts = gpu_model.body_branch_start.numpy()
    table = gpu_model.body_branches.numpy()
    paths = [np.r_[0, table[first:end]] for first, end in zip(starts, starts[1:])]
    if len(paths) != BRANCHES or max(map(len, paths)) != BODIES:
        raise RuntimeError("The SONIC 089 branch topology changed")
    for path in paths:
        if not np.array_equal(model.body_parentid[path[1:]], path[:-1]):
            raise RuntimeError("Expected every branch to form one root-to-leaf path")
    return paths


def prepare_inputs(layout, model, paths, worlds):
    branch_data = np.full((BRANCHES, layout["p_scalars"]), np.nan, dtype=np.float64)
    for branch, path in enumerate(paths):
        body_count = len(path)
        first_joint = np.ones(BODIES)
        first_joint[:body_count] = np.maximum(1, model.body_jntadr[path] + 1)
        counts = np.zeros(BODIES)
        counts[:body_count] = model.body_jntnum[path]
        position = np.zeros((BODIES, 3))
        orientation = np.zeros((BODIES, 4))
        orientation[:, 0] = 1.0
        position[:body_count] = model.body_pos[path]
        orientation[:body_count] = model.body_quat[path]
        values = {
            "qReference": model.qpos0,
            "firstJoint": first_joint,
            "jointCount": counts,
            "jointKind": model.jnt_type,
            "positionStart": model.jnt_qposadr + 1,
            "localPosition": position,
            "localOrientation": orientation,
            "localAnchor": model.jnt_pos,
            "localAxis": model.jnt_axis,
        }
        for name, value in values.items():
            branch_data[branch, slot_range(layout, name, "P", value.size)] = value.reshape(-1)
    return np.tile(branch_data, (worlds, 1))


class BranchSolver:
    def __init__(self, model, gpu_model, data, cubin, threads):
        description = json.loads(cubin.with_name("layout.json").read_text())
        self.layout = description["layout"]
        paths = branches(gpu_model, model)
        inputs = prepare_inputs(self.layout, model, paths, data.nworld)
        self.clock = ClockSolver(cubin, FIXTURE, inputs, description, threads=threads)
        owners = np.full(model.nbody, -1, dtype=np.int32)
        for branch, path in enumerate(paths):
            for row, body in enumerate(path):
                if owners[body] < 0:
                    owners[body] = branch * BODIES + row
        if (owners < 0).any():
            raise RuntimeError("A body is missing from the branch schedule")
        self.body_owner = wp.array(owners, dtype=wp.int32)
        self.joint_owner = wp.array(owners[model.jnt_bodyid] // BODIES, dtype=wp.int32)

    @contextmanager
    def replace(self, data):
        original = wp.launch
        calls = 0
        p = self.clock.p
        q_offset = slot_range(self.layout, "q", "P", POSITIONS).start
        position = slot_range(self.layout, "position", "P", BODIES * 3).start
        orientation = slot_range(self.layout, "orientation", "P", BODIES * 4).start
        anchor = slot_range(self.layout, "anchor", "P", JOINTS * 3).start
        axis = slot_range(self.layout, "axis", "P", JOINTS * 3).start

        def dispatch(operation, *args, **kwargs):
            nonlocal calls
            if operation is not smooth._kinematics_branch:
                return original(operation, *args, **kwargs)
            calls += 1
            original(copy_pose, dim=(p.shape[0], POSITIONS), inputs=[data.qpos, BRANCHES, q_offset], outputs=[p])
            self.clock.run()
            original(
                publish_frames, dim=data.xpos.shape, inputs=[p, self.body_owner, position, orientation],
                outputs=[data.xpos, data.xquat],
            )
            original(
                publish_axes, dim=data.xanchor.shape, inputs=[p, self.joint_owner, anchor, axis],
                outputs=[data.xanchor, data.xaxis],
            )
            return None

        with patch.object(wp, "launch", dispatch):
            yield
        if calls != 1:
            raise RuntimeError(f"Expected to replace one branch kernel, replaced {calls}")


def read(solver, layout, name, worlds, count, width):
    cells = slot_range(layout, name, "P", count * width)
    return solver.p[:, cells].numpy().astype(np.float32).reshape(worlds, BRANCHES, count, width)


def compare_frames(solver, layout, data, paths, model, step):
    fields = [
        ("position", data.xpos, BODIES, 3),
        ("orientation", data.xquat, BODIES, 4),
        ("anchor", data.xanchor, JOINTS, 3),
        ("axis", data.xaxis, JOINTS, 3),
    ]
    compared = 0
    mismatches = 0
    maximum = 0.0
    for name, reference, count, width in fields:
        expected = reference.numpy()
        actual = read(solver, layout, name, data.nworld, count, width)
        for branch, path in enumerate(paths):
            if count == BODIES:
                left, right = expected[:, path], actual[:, branch, :len(path)]
            else:
                joints = model.body_jntadr[path[model.body_jntnum[path] > 0]]
                left, right = expected[:, joints], actual[:, branch, joints]
            if not np.isfinite(right).all():
                raise RuntimeError(f"Non-finite {name} at step {step} branch {branch}")
            compared += right.size
            mismatches += int(np.count_nonzero(left.view(np.uint32) != right.view(np.uint32)))
            maximum = max(maximum, float(np.max(np.abs(left - right))))
    return compared, mismatches, maximum


def replay(args, report, launch, cubin, description):
    model = load(args.xml)
    initial = start_state(model, report["scene"])
    layout = description["layout"]
    with wp.ScopedDevice("cuda:0"):
        gpu_model, data = gpu_data(model, initial, report["worlds"])
        paths = branches(gpu_model, model)
        inputs = prepare_inputs(layout, model, paths, data.nworld)
        solver = ClockSolver(cubin, FIXTURE, inputs, description, threads=launch["blockX"])
        total, different, max_error = 0, 0, 0.0
        try:
            if solver.dimensions["gridX"] != launch["gridX"]:
                raise RuntimeError("Generated branch launch does not match Warp's grid")
            offset = slot_range(layout, "q", "P", POSITIONS).start
            for step in range(1, STEPS + 1):
                mjw.step(gpu_model, data)
                smooth.kinematics1(gpu_model, data)
                wp.launch(copy_pose, dim=(len(inputs), POSITIONS),
                          inputs=[data.qpos, BRANCHES, offset], outputs=[solver.p])
                solver.run()
                if (solver.status.numpy() < 0).any():
                    raise RuntimeError(f"Generated branch solver failed at step {step}")
                count, mismatches, error = compare_frames(solver, layout, data, paths, model, step)
                total += count
                different += mismatches
                max_error = max(max_error, error)
        finally:
            solver.close()
    print(json.dumps({
        "worlds": report["worlds"], "steps": STEPS, "grid_blocks": launch["gridX"],
        "block_threads": launch["blockX"], "scalars_compared": total,
        "bit_mismatches": different, "max_absolute_error": max_error,
    }))
    if different:
        raise SystemExit("Kinematic branches differ from MuJoCo Warp")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("xml", type=Path)
    parser.add_argument("deployment", type=Path)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--nvcc", default="nvcc")
    args = parser.parse_args()
    check_gpu_versions()
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    args.output = args.output.resolve()
    args.xml = args.xml.resolve()
    report = json.loads(args.deployment.read_text())
    if report["model_sha256"] != hashlib.sha256(args.xml.read_bytes()).hexdigest():
        raise RuntimeError("XML does not match the profiled Warp deployment")
    args.sm = report["fixture"]["cuda_sm"]
    launch = next(node for node in report["kernel_launches"] if node["kernel"].startswith("_kinematics_branch_"))
    args.output.mkdir()
    cubin = export_cuda(
        args, Path(__file__).with_name(FIXTURE + ".mo"), "agibot-089-kinematic-branch",
        {"layout.json": Path(__file__).with_name("layout.json.jinja").read_text()},
    )
    replay(args, report, launch, cubin, json.loads(cubin.with_name("layout.json").read_text()))


if __name__ == "__main__":
    main()
