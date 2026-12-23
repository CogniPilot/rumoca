"""Compare the generated sparse connect rows for the six SONIC 089 loop closures."""

import argparse
from contextlib import contextmanager
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import constraint
from mujoco_warp._src.types import ConstraintType, DisableBit, JointType, ObjType, SolverType, vec5, vec12
import numpy as np
import warp as wp

from cuda_replay import emit_resident_operators, resident_call_preamble
from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

SOURCE = Path(__file__).resolve().parent
FIXTURE = "Agibot089ConnectRows"
BLOCK = 256
Vec7 = wp.types.vector(length=7, dtype=wp.float32)
Vec9 = wp.types.vector(length=9, dtype=wp.float32)


def emit_preamble(args):
    scalar, vector, motion, boolean = ("real", []), ("real", [3]), ("real", [6]), ("boolean", [])
    specs = (
        ("ANCHOR", [vector, ("real", [4]), vector], [3]),
        ("COLUMN", [motion] * 3 + [vector] * 4 + [motion] * 3 + [scalar] + [boolean] * 3, [9]),
        ("ROW", [vector] * 3 + [scalar] * 2 + [("real", [2]), ("real", [5]), boolean], [7]),
    )
    generated, code = emit_resident_operators(
        args, SOURCE / (FIXTURE + ".mo"), "agibot-089-connect-rows", "RMC_CONNECT", specs,
    )
    preamble = generated / "connect_rows.cuh"
    preamble.write_text(code)
    return preamble


@wp.func_native(r"""
    const float p[3] = {position[0], position[1], position[2]};
    const float q[4] = {orientation[0], orientation[1], orientation[2], orientation[3]};
    const float a[3] = {anchor[0], anchor[1], anchor[2]};
    const void* inputs[] = {p, q, a};
    wp::vec3 result;
    void* outputs[] = {result.c};
    RMC_CONNECT_FRAME
    if (RMC_CONNECT_ANCHOR(inputs, outputs, nullptr RMC_CONNECT_FRAME_ARG))
        return wp::vec3(NAN);
    return result;
""")
def generated_anchor(position: wp.vec3, orientation: wp.quat, anchor: wp.vec3) -> wp.vec3:
    """Transform one local anchor into world coordinates."""


@wp.func_native(r"""
    const void* inputs[] = {axis.c, derivative.c, owner.c, point1.c, point2.c, center1.c,
                            center2.c, body1.c, body2.c, partial.c, &velocity,
                            &affects1, &affects2, &quaternion_axis};
    wp::vec_t<9, float> result;
    void* outputs[] = {result.c};
    RMC_CONNECT_FRAME
    if (RMC_CONNECT_COLUMN(inputs, outputs, nullptr RMC_CONNECT_FRAME_ARG))
        return wp::vec_t<9, float>(NAN);
    return result;
""")
def generated_column(axis: wp.spatial_vector, derivative: wp.spatial_vector, owner: wp.spatial_vector,
                     point1: wp.vec3, point2: wp.vec3, center1: wp.vec3, center2: wp.vec3,
                     body1: wp.spatial_vector, body2: wp.spatial_vector, partial: wp.spatial_vector,
                     velocity: float, affects1: bool, affects2: bool, quaternion_axis: bool) -> Vec9:
    """Evaluate a sparse column and advance the two row-velocity sums."""


@wp.func_native(r"""
    const void* inputs[] = {gap.c, velocity.c, shift.c, &weight, &timestep, solref.c, solimp.c, &refsafe};
    wp::vec_t<7, float> result;
    void* outputs[] = {result.c};
    RMC_CONNECT_FRAME
    if (RMC_CONNECT_ROW(inputs, outputs, nullptr RMC_CONNECT_FRAME_ARG))
        return wp::vec_t<7, float>(NAN);
    return result;
""")
def generated_rows(gap: wp.vec3, velocity: wp.vec3, shift: wp.vec3, weight: float, timestep: float,
                   solref: wp.vec2, solimp: vec5, refsafe: bool) -> Vec7:
    """Evaluate regularization and the three reference accelerations."""


def connect_kernel(preamble):
    options = {"enable_backward": False, "extra_build_options": wp.ModuleBuildOptions(
        extra_cuda_preamble=resident_call_preamble(preamble, "RMC_CONNECT"))}

    # Sparse traversal and allocation follow MuJoCo Warp 4.1.0, constraint.py.
    # Copyright 2025 The Newton Developers. SPDX-License-Identifier: Apache-2.0
    @wp.kernel(module="unique", module_options=options, grid_stride=False)
    def _equality_connect_generated(
        timestep: wp.array[float], disableflags: int, root: wp.array[int], weld: wp.array[int],
        dof_count: wp.array[int], dof_address: wp.array[int], weight: wp.array2d[wp.vec2],
        joint_type: wp.array[int], joint_dof: wp.array[int], dof_body: wp.array[int],
        dof_joint: wp.array[int], parent: wp.array[int], object1: wp.array[int], object2: wp.array[int],
        solref: wp.array2d[wp.vec2], solimp: wp.array2d[vec5], anchor: wp.array2d[vec12],
        ancestor: wp.array2d[int], connect: wp.array[int], qvel: wp.array2d[float], active: wp.array2d[bool],
        xpos: wp.array2d[wp.vec3], xquat: wp.array2d[wp.quat], center: wp.array2d[wp.vec3],
        axis: wp.array2d[wp.spatial_vector], body_velocity: wp.array2d[wp.spatial_vector],
        axis_derivative: wp.array2d[wp.spatial_vector], row_capacity: int, nnz_capacity: int,
        ne: wp.array[int], nefc: wp.array[int], row_type: wp.array2d[int], row_id: wp.array2d[int],
        group_address: wp.array2d[int], group_width: wp.array2d[int], groups: wp.array[int],
        row_width: wp.array2d[int], row_address: wp.array2d[int], columns: wp.array3d[int],
        jacobian: wp.array3d[float], position: wp.array2d[float], margin: wp.array2d[float],
        diagonal: wp.array2d[float], velocity: wp.array2d[float], reference: wp.array2d[float],
        frictionloss: wp.array2d[float], nnz: wp.array[int],
    ):
        world, index = wp.tid()
        equality = connect[index]
        if not active[world, equality]:
            return
        data = anchor[world % anchor.shape[0], equality]
        body1 = object1[equality]
        body2 = object2[equality]
        point1 = generated_anchor(xpos[world, body1], xquat[world, body1], wp.vec3(data[0], data[1], data[2]))
        point2 = generated_anchor(xpos[world, body2], xquat[world, body2], wp.vec3(data[3], data[4], data[5]))
        gap = point1 - point2
        body1 = weld[body1]
        body2 = weld[body2]
        width = int(0)
        a = dof_address[body1] + dof_count[body1] - 1
        b = dof_address[body2] + dof_count[body2] - 1
        while a >= 0 or b >= 0:
            dof = wp.max(a, b)
            if a == dof:
                a = parent[a]
            if b == dof:
                b = parent[b]
            width += 1
        address = constraint._reserve_efc_nnz(nefc, row_capacity, nnz_capacity, world, 3, width, nnz)
        if address < 0:
            return
        wp.atomic_add(ne, world, 3)
        base = wp.atomic_add(nefc, world, 3)
        if base >= row_capacity:
            return
        rows = wp.min(3, row_capacity - base)
        group = wp.atomic_add(groups, world, 1)
        group_address[world, group] = base
        group_width[world, group] = rows
        for i in range(3):
            if i < rows:
                row_address[world, base + i] = address + i * width
                row_width[world, base + i] = width

        partial = wp.spatial_vector(wp.vec3(0.0), wp.vec3(0.0))
        column_index = int(0)
        a = dof_address[body1] + dof_count[body1] - 1
        b = dof_address[body2] + dof_count[body2] - 1
        while a >= 0 or b >= 0:
            dof = wp.max(a, b)
            if a == dof:
                a = parent[a]
            if b == dof:
                b = parent[b]
            joint = dof_joint[dof]
            kind = joint_type[joint]
            rotation = kind == JointType.BALL.value or (kind == JointType.FREE.value and dof >= joint_dof[joint] + 3)
            result = generated_column(
                axis[world, dof], axis_derivative[world, dof], body_velocity[world, dof_body[dof]],
                point1, point2, center[world, root[body1]], center[world, root[body2]],
                body_velocity[world, body1], body_velocity[world, body2], partial, qvel[world, dof],
                ancestor[body1, dof] != 0, ancestor[body2, dof] != 0, rotation,
            )
            for i in range(3):
                if i < rows:
                    entry = address + i * width + column_index
                    columns[world, 0, entry] = dof
                    jacobian[world, 0, entry] = result[i]
            partial = wp.spatial_vector(wp.vec3(result[3], result[4], result[5]), wp.vec3(result[6], result[7], result[8]))
            column_index += 1

        row_velocity = wp.spatial_top(partial)
        shift = wp.spatial_bottom(partial)
        weight_id = world % weight.shape[0]
        inverse_weight = weight[weight_id, body1][0] + weight[weight_id, body2][0]
        props = generated_rows(
            gap, row_velocity, shift, inverse_weight, timestep[world % timestep.shape[0]],
            solref[world % solref.shape[0], equality], solimp[world % solimp.shape[0], equality],
            not (disableflags & DisableBit.REFSAFE.value),
        )
        for i in range(rows):
            row = base + i
            row_type[world, row] = ConstraintType.EQUALITY.value
            row_id[world, row] = equality
            position[world, row] = props[4 + i]
            margin[world, row] = 0.0
            diagonal[world, row] = props[0]
            velocity[world, row] = row_velocity[i]
            reference[world, row] = props[1 + i]
            frictionloss[world, row] = 0.0

    return _equality_connect_generated


class ConnectRowStage:
    def __init__(self, model, data, preamble, report):
        if (model.opt.solver != SolverType.NEWTON or not model.is_sparse or model.nv != 61
                or model.eq_connect_adr.size != 6 or not np.all(model.eq_objtype.numpy() == ObjType.BODY.value)):
            raise RuntimeError("Expected SONIC 089's six sparse body connect constraints")
        self.original = constraint._equality_connect(True, True, False)
        self.generated = connect_kernel(preamble.read_text())
        self.dimensions = (data.nworld, model.eq_connect_adr.size)
        self.grid = (self.dimensions[0] * self.dimensions[1] + BLOCK - 1) // BLOCK
        launch = next(item for item in report["kernel_launches"] if item["kernel"].startswith("_equality_connect__"))
        if launch["blockX"] != BLOCK or (data.nworld == report["worlds"] and launch["gridX"] != self.grid):
            raise RuntimeError("Unexpected Warp launch for connect rows")
        wp.load_module(module=self.generated.module, device=data.qvel.device, block_dim=BLOCK)

    def arguments(self, kwargs):
        if kwargs["dim"] != self.dimensions or kwargs.get("block_dim", BLOCK) != BLOCK:
            raise RuntimeError("Unexpected continuous connect row launch")
        # Unused dense, site and discrete arguments are omitted from this specialization.
        inputs = kwargs["inputs"]
        used = (2, 3, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 16, 17, 19, 20, 21,
                22, 23, 24, 25, 26, 27, 29, 30, 31, 32, 34, 35)
        return dict(kwargs, inputs=[inputs[index] for index in used])

    @contextmanager
    def replace(self):
        original_launch = wp.launch

        def dispatch(kernel, *args, **kwargs):
            if kernel is self.original:
                return original_launch(self.generated, *args, **self.arguments(kwargs))
            return original_launch(kernel, *args, **kwargs)

        with patch.object(wp, "launch", dispatch):
            yield


def canonical(outputs):
    group_base = outputs[4].numpy()
    active = np.arange(group_base.shape[1]) < outputs[6].numpy()[:, None]
    world, _ = np.nonzero(active)
    group_base = group_base[active]
    width = outputs[5].numpy()[active]
    group_id = outputs[3].numpy()[world, group_base]
    order = np.lexsort((group_id, world))
    world, base, width = world[order], group_base[order], width[order]
    row = base[:, None] + np.arange(3)
    used = np.arange(3) < width[:, None]
    row_world = np.broadcast_to(world[:, None], row.shape)[used]
    row = row[used]
    if len(np.unique(np.stack((row_world, row), axis=1), axis=0)) != len(row):
        raise AssertionError("Two equality blocks claim the same row")
    fields = [world.astype(np.int32), group_id[order], width]
    fields.extend(outputs[i].numpy()[row_world, row] for i in (2, 3, 7, 11, 12, 13, 14, 15, 16))
    address = outputs[8].numpy()[row_world, row]
    counts = fields[5]
    entry_offset = np.arange(counts.sum()) - np.repeat(np.cumsum(counts) - counts, counts)
    entry_address = np.repeat(address, counts) + entry_offset
    entry_world = np.repeat(row_world, counts)
    fields.extend(outputs[i].numpy()[entry_world, 0, entry_address] for i in (9, 10))
    return fields, len(row), len(entry_address)


def verify(preamble, report, model, worlds):
    engine, data = gpu_data(model, start_state(model, "collision"), worlds)
    stage = ConnectRowStage(engine, data, preamble, report)
    original_launch = wp.launch
    total_rows, total_entries, calls = 0, 0, 0
    rng = np.random.default_rng(157)

    def dispatch(kernel, *args, **kwargs):
        nonlocal total_rows, total_entries, calls
        if kernel is not stage.original:
            return original_launch(kernel, *args, **kwargs)
        expected = kwargs["outputs"]
        candidate = [wp.clone(output) for output in expected]
        original_launch(stage.generated, *args, **dict(stage.arguments(kwargs), outputs=candidate))
        result = original_launch(kernel, *args, **kwargs)
        for counter in (0, 1, 6, 17):
            np.testing.assert_array_equal(candidate[counter].numpy(), expected[counter].numpy())
        actual, rows, entries = canonical(candidate)
        wanted, _, _ = canonical(expected)
        for number, (test, ref) in enumerate(zip(actual, wanted)):
            np.testing.assert_array_equal(test.view(np.uint32), ref.view(np.uint32),
                                          err_msg=f"connect field {number} at step {calls}")
        total_rows += rows
        total_entries += entries
        calls += 1
        return result

    with patch.object(wp, "launch", dispatch):
        for step in range(STEPS):
            if step % 4 == 0:
                wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
            mjw.step(engine, data)
    if calls != STEPS or not total_rows or not total_entries:
        raise RuntimeError("Expected active connect rows at every step")
    return dict(worlds=worlds, steps=STEPS, rows=total_rows, jacobian_entries=total_entries,
                threads=BLOCK, grid=stage.grid)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("deployment", type=Path)
    parser.add_argument("xml", type=Path)
    parser.add_argument("--preamble", type=Path)
    parser.add_argument("--worlds", type=int)
    args = parser.parse_args()
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    check_gpu_versions()
    report = json.loads(args.deployment.read_text())
    worlds = report["worlds"] if args.worlds is None else args.worlds
    if worlds <= 0 or report["fixture"]["cuda_sm"] != 86:
        parser.error("Expected a positive batch size and the pinned sm86 report")
    with wp.ScopedDevice("cuda:0"):
        preamble = args.preamble if args.preamble is not None else emit_preamble(args)
        print(json.dumps(verify(preamble, report, load(args.xml.resolve()), worlds)), flush=True)


if __name__ == "__main__":
    main()
