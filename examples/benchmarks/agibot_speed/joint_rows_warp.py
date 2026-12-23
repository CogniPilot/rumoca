"""Replay continuous sparse joint constraint rows using generated SONIC 089 equations."""

import argparse
from contextlib import contextmanager
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import constraint
from mujoco_warp._src.types import ConstraintType, DisableBit, SolverType, vec5
import numpy as np
import warp as wp

from cuda_replay import emit_cuda
from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

SOURCE = Path(__file__).resolve().parent
FIXTURE = "Agibot089JointRows"
BLOCK = 256


def emit_preamble(args):
    args.output = args.output.resolve()
    args.output.mkdir()
    generated = emit_cuda(
        args, SOURCE / (FIXTURE + ".mo"), "agibot-089-joint-rows",
        {"joint_rows.json": '{"owners": {{ typed_pure_calls.owners|tojson }}, '
                            '"workspace": {{ solve_blocks.lanes.workspace.lane_bytes }}}'},
    )
    metadata = json.loads((generated / "joint_rows.json").read_text())
    preamble = generated / "joint_rows.cuh"
    code = "namespace agibot_joint_rows {\n" + (generated / (FIXTURE + "_ode.cu")).read_text() + "\n}\n"
    real = {"kind": "real", "profile": {"format": "binary32"}}
    boolean = {"kind": "boolean"}
    specs = {"ROW": ([(real, [])] * 5 + [(real, [2]), (real, [5]), (boolean, []), (boolean, [])], [3]),
             "LIMIT": ([(real, [])] * 4, [4])}
    for name, (signature, dimensions) in specs.items():
        owner, = [candidate for candidate in metadata["owners"]
                  if [(arg["scalar"], arg["dimensions"]) for arg in candidate["inputs"]] == signature
                  and len(candidate["outputs"]) == 1
                  and candidate["outputs"][0]["value_type"]["dimensions"] == dimensions
                  and candidate["outputs"][0]["value_type"]["scalar"] == real]
        code += f'#define RMC_JOINT_{name} agibot_joint_rows::rumoca_pure_{owner["id"]}\n'
    preamble.write_text(code + f'#define RMC_JOINT_WORK {metadata["workspace"]}u\n')
    return preamble


@wp.func_native(r"""
    const float refs[2] = {solref[0], solref[1]};
    const float imps[5] = {solimp[0], solimp[1], solimp[2], solimp[3], solimp[4]};
    const void* inputs[] = {&gap, &margin, &velocity, &weight, &timestep, refs, imps, &friction, &refsafe};
    float row[3];
    void* outputs[] = {row};
    alignas(8) unsigned char workspace[RMC_JOINT_WORK];
    if (RMC_JOINT_ROW(inputs, outputs, nullptr, workspace))
        return wp::vec3(NAN, NAN, NAN);
    return wp::vec3(row[0], row[1], row[2]);
""")
def generated_row(gap: float, margin: float, velocity: float, weight: float, timestep: float,
                  solref: wp.vec2, solimp: vec5, friction: bool, refsafe: bool) -> wp.vec3:
    """Evaluate the continuous row properties in Binary32."""


@wp.func_native(r"""
    const void* inputs[] = {&position, &lower, &upper, &margin};
    float distances[4];
    void* outputs[] = {distances};
    alignas(8) unsigned char workspace[RMC_JOINT_WORK];
    if (RMC_JOINT_LIMIT(inputs, outputs, nullptr, workspace))
        return wp::vec4(NAN, NAN, NAN, NAN);
    return wp::vec4(distances[0], distances[1], distances[2], distances[3]);
""")
def generated_distances(position: float, lower: float, upper: float, margin: float) -> wp.vec4:
    """Evaluate lower and upper limit activation."""


def kernels(preamble):
    options = {"enable_backward": False, "extra_build_options": wp.ModuleBuildOptions(extra_cuda_preamble=preamble)}

    # The constraint row reservation and publication follow MuJoCo Warp 4.1.0, constraint.py.
    # Copyright 2025 The Newton Developers. SPDX-License-Identifier: Apache-2.0
    @wp.kernel(module="unique", module_options=options, grid_stride=False)
    def _friction_dof_generated(
        nv: int, timestep: wp.array[float], disableflags: int, solref: wp.array2d[wp.vec2],
        solimp: wp.array2d[vec5], friction: wp.array2d[float], weight: wp.array2d[float],
        qvel: wp.array2d[float], row_capacity: int, nnz_capacity: int,
        nf: wp.array[int], nefc: wp.array[int], row_type: wp.array2d[int], row_id: wp.array2d[int],
        row_width: wp.array2d[int], row_address: wp.array2d[int], columns: wp.array3d[int],
        jacobian: wp.array3d[float], position: wp.array2d[float], margin: wp.array2d[float],
        diagonal: wp.array2d[float], velocity: wp.array2d[float], reference: wp.array2d[float],
        frictionloss: wp.array2d[float], friction_address: wp.array2d[int], nnz: wp.array[int],
    ):
        world, dof = wp.tid()
        loss = friction[world % friction.shape[0], dof]
        if loss <= 0.0:
            friction_address[world, dof] = -1
            return
        address = constraint._reserve_efc_nnz(nefc, row_capacity, nnz_capacity, world, 1, 1, nnz)
        if address < 0:
            friction_address[world, dof] = -1
            return
        wp.atomic_add(nf, world, 1)
        row = wp.atomic_add(nefc, world, 1)
        if row >= row_capacity:
            friction_address[world, dof] = -1
            return
        row_width[world, row] = 1
        row_address[world, row] = address
        columns[world, 0, address] = dof
        jacobian[world, 0, address] = 1.0
        friction_address[world, dof] = row
        speed = qvel[world, dof]
        prop = generated_row(0.0, 0.0, speed, weight[world % weight.shape[0], dof],
                             timestep[world % timestep.shape[0]], solref[world % solref.shape[0], dof],
                             solimp[world % solimp.shape[0], dof], True, not (disableflags & DisableBit.REFSAFE.value))
        row_type[world, row] = ConstraintType.FRICTION_DOF.value
        row_id[world, row] = dof
        position[world, row] = prop[2]
        margin[world, row] = 0.0
        diagonal[world, row] = prop[0]
        velocity[world, row] = speed
        reference[world, row] = prop[1]
        frictionloss[world, row] = loss

    @wp.kernel(module="unique", module_options=options, grid_stride=False)
    def _limit_slide_hinge_generated(
        nv: int, timestep: wp.array[float], disableflags: int,
        qpos_address: wp.array[int], dof_address: wp.array[int], solref: wp.array2d[wp.vec2],
        solimp: wp.array2d[vec5], joint_range: wp.array2d[wp.vec2], joint_margin: wp.array2d[float],
        weight: wp.array2d[float], limited_joints: wp.array[int],
        qpos: wp.array2d[float], qvel: wp.array2d[float], row_capacity: int, nnz_capacity: int,
        nl: wp.array[int], nefc: wp.array[int], row_type: wp.array2d[int], row_id: wp.array2d[int],
        group_address: wp.array2d[int], group_width: wp.array2d[int], groups: wp.array[int],
        row_width: wp.array2d[int], row_address: wp.array2d[int], columns: wp.array3d[int],
        jacobian: wp.array3d[float], position: wp.array2d[float], margin: wp.array2d[float],
        diagonal: wp.array2d[float], velocity: wp.array2d[float], reference: wp.array2d[float],
        frictionloss: wp.array2d[float], nnz: wp.array[int],
    ):
        world, index = wp.tid()
        joint = limited_joints[index]
        bounds = joint_range[world % joint_range.shape[0], joint]
        margin_value = joint_margin[world % joint_margin.shape[0], joint]
        distances = generated_distances(qpos[world, qpos_address[joint]], bounds[0], bounds[1], margin_value)
        rows = int(distances[3])
        if rows == 0:
            return
        address = constraint._reserve_efc_nnz(nefc, row_capacity, nnz_capacity, world, rows, 1, nnz)
        if address < 0:
            return
        wp.atomic_add(nl, world, rows)
        base = wp.atomic_add(nefc, world, rows)
        if base >= row_capacity:
            return
        rows = wp.min(rows, row_capacity - base)
        group = wp.atomic_add(groups, world, 1)
        group_address[world, group] = base
        group_width[world, group] = rows
        dof = dof_address[joint]
        speed = qvel[world, dof]
        step = timestep[world % timestep.shape[0]]
        inverse_weight = weight[world % weight.shape[0], dof]
        refs = solref[world % solref.shape[0], joint]
        imps = solimp[world % solimp.shape[0], joint]
        for offset in range(rows):
            row = base + offset
            lower = distances[2] != 0.0 and offset == 0
            jac = wp.where(lower, 1.0, -1.0)
            gap = wp.where(lower, distances[0], distances[1]) - margin_value
            row_width[world, row] = 1
            row_address[world, row] = address + offset
            columns[world, 0, address + offset] = dof
            jacobian[world, 0, address + offset] = jac
            row_speed = jac * speed
            prop = generated_row(gap, margin_value, row_speed, inverse_weight, step, refs, imps,
                                 False, not (disableflags & DisableBit.REFSAFE.value))
            row_type[world, row] = ConstraintType.LIMIT_JOINT.value
            row_id[world, row] = joint
            position[world, row] = prop[2]
            margin[world, row] = margin_value
            diagonal[world, row] = prop[0]
            velocity[world, row] = row_speed
            reference[world, row] = prop[1]
            frictionloss[world, row] = 0.0

    return _friction_dof_generated, _limit_slide_hinge_generated


class JointRowStage:
    def __init__(self, model, data, preamble, report):
        if model.opt.solver != SolverType.NEWTON or not model.is_sparse or model.ntendon or model.nv != 61:
            raise RuntimeError("Expected SONIC 089's sparse continuous joint constraints")
        self.original = (constraint._friction_dof(True, False), constraint._limit_slide_hinge(True, True, False))
        self.generated = kernels(preamble.read_text())
        self.dimensions = ((data.nworld, model.nv), (data.nworld, model.jnt_limited_slide_hinge_adr.size))
        for prefix, dim, kernel in zip(("_friction_dof__", "_limit_slide_hinge__"), self.dimensions, self.generated):
            launch = next(item for item in report["kernel_launches"] if item["kernel"].startswith(prefix))
            if launch["blockX"] != BLOCK or (data.nworld == report["worlds"] and launch["gridX"] != self.grid(dim)):
                raise RuntimeError(f"Unexpected Warp launch for {prefix}")
            wp.load_module(module=kernel.module, device=data.qvel.device, block_dim=BLOCK)

    @staticmethod
    def grid(dim):
        return (dim[0] * dim[1] + BLOCK - 1) // BLOCK

    def validate_launch(self, stage, kwargs):
        if kwargs["dim"] != self.dimensions[stage] or kwargs.get("block_dim", BLOCK) != BLOCK:
            raise RuntimeError("Unexpected joint row launch")

    @contextmanager
    def replace(self):
        original_launch = wp.launch

        def dispatch(kernel, *args, **kwargs):
            if kernel in self.original:
                stage = self.original.index(kernel)
                self.validate_launch(stage, kwargs)
                kernel = self.generated[stage]
            return original_launch(kernel, *args, **kwargs)

        with patch.object(wp, "launch", dispatch):
            yield


def canonical(outputs, first, stage):
    count = outputs[1].numpy()
    end = np.minimum(count, outputs[2].shape[1])
    world, row = np.nonzero((np.arange(outputs[2].shape[1]) >= first[:, None])
                            & (np.arange(outputs[2].shape[1]) < end[:, None]))
    width_offset = 4 if stage == 0 else 7
    width, address, column, jacobian = (item.numpy() for item in outputs[width_offset:width_offset + 4])
    fields = [item.numpy()[world, row] for item in outputs[2:4]]
    fields.extend((width[world, row], column[world, 0, address[world, row]],
                   jacobian[world, 0, address[world, row]]))
    fields.extend(item.numpy()[world, row] for item in outputs[width_offset + 4:width_offset + 10])
    if stage == 0:
        addresses = outputs[14].numpy()
        active_world, active_dof = np.nonzero(addresses >= 0)
        np.testing.assert_array_equal(outputs[3].numpy()[active_world, addresses[active_world, active_dof]], active_dof)
        np.testing.assert_equal(len(active_dof), len(row))
    else:
        group_address = outputs[4].numpy()
        active_group = ((np.arange(group_address.shape[1]) < outputs[6].numpy()[:, None])
                        & (group_address >= first[:, None]) & (group_address < end[:, None]))
        group_world, _ = np.nonzero(active_group)
        group_row = group_address[active_group]
        group_width = outputs[5].numpy()[active_group]
        joint_id = outputs[3].numpy()
        np.testing.assert_equal(group_width.sum(), len(row))
        for offset in (0, 1):
            selected = group_width > offset
            np.testing.assert_array_equal(joint_id[group_world[selected], group_row[selected] + offset],
                                          joint_id[group_world[selected], group_row[selected]])
    order = np.lexsort((fields[4], fields[1], world))
    # Include the world in the sorted identity so equal-sized swaps across worlds fail.
    return [np.ascontiguousarray(field[order], dtype=field.dtype).view(np.uint32)
            for field in [world.astype(np.int32), *fields]]


def verify(preamble, report, model, worlds):
    engine, data = gpu_data(model, start_state(model, "collision"), worlds)
    stage = JointRowStage(engine, data, preamble, report)
    original_launch = wp.launch
    total = [0, 0]
    calls = [0, 0]
    rng = np.random.default_rng(157)

    def dispatch(kernel, *args, **kwargs):
        if kernel not in stage.original:
            return original_launch(kernel, *args, **kwargs)
        index = stage.original.index(kernel)
        stage.validate_launch(index, kwargs)
        expected = kwargs["outputs"]
        first = expected[1].numpy()
        candidate = [wp.clone(output) for output in expected]
        original_launch(stage.generated[index], *args, **dict(kwargs, outputs=candidate))
        result = original_launch(kernel, *args, **kwargs)
        counters = (0, 1, 15) if index == 0 else (0, 1, 6, 17)
        for counter in counters:
            np.testing.assert_array_equal(candidate[counter].numpy(), expected[counter].numpy())
        fields = canonical(candidate, first, index)
        for number, (actual, wanted) in enumerate(zip(fields, canonical(expected, first, index))):
            np.testing.assert_array_equal(actual, wanted, err_msg=f"joint kernel {index} field {number}")
        total[index] += len(fields[0])
        calls[index] += 1
        return result

    with patch.object(wp, "launch", dispatch):
        for step in range(STEPS):
            if step % 4 == 0:
                wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
            mjw.step(engine, data)
    if calls != [STEPS] * 2 or not all(total):
        raise RuntimeError(f"Expected active friction and limit rows, found {total} in {calls} launches")
    return dict(worlds=worlds, steps=STEPS, friction_rows=total[0], limit_rows=total[1], threads=BLOCK,
                friction_grid=stage.grid(stage.dimensions[0]), limit_grid=stage.grid(stage.dimensions[1]))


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
