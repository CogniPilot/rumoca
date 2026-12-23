"""Use generated Modelica contact columns inside Warp's sparse scatter deployment."""

import argparse
from contextlib import contextmanager
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import constraint
from mujoco_warp._src.types import ConeType, DeterminismType
import numpy as np
import warp as wp

from cuda_replay import emit_cuda
from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

SOURCE = Path(__file__).resolve().parent
FIXTURE = "Agibot089ContactJacobian"
ROWS = 4
LANES = 8
Vec8 = wp.types.vector(length=8, dtype=wp.float32)


def emit_preamble(args):
    args.output = args.output.resolve()
    args.output.mkdir()
    generated = emit_cuda(
        args, SOURCE / (FIXTURE + ".mo"), "agibot-089-contact-jacobian-column",
        {"jacobian.json": '{"owners": {{ typed_pure_calls.owners|tojson }}, '
                          '"workspace": {{ solve_blocks.lanes.workspace.lane_bytes }}}'},
    )
    metadata = json.loads((generated / "jacobian.json").read_text())
    shapes = [[6], [3], [3], [3, 3], [2], [4], [], [], []]
    owner, = [entry for entry in metadata["owners"]
              if [arg["dimensions"] for arg in entry["inputs"]] == shapes
              and [out["value_type"]["dimensions"] for out in entry["outputs"]] == [[8]]]
    real = {"kind": "real", "profile": {"format": "binary32"}}
    if (any(arg["scalar"] != real for arg in owner["inputs"][:7])
            or any(arg["scalar"]["kind"] != "boolean" for arg in owner["inputs"][7:])
            or owner["outputs"][0]["value_type"]["scalar"] != real):
        raise RuntimeError("Unexpected generated contact-column ABI")
    preamble = generated / "contact_column.cuh"
    preamble.write_text(
        "namespace agibot_contact_column {\n" + (generated / (FIXTURE + "_ode.cu")).read_text()
        + "\n}\n"
        + f'#define RMC_CONTACT_COLUMN agibot_contact_column::rumoca_pure_{owner["id"]}\n'
        + f'#define RMC_CONTACT_COLUMN_WORK {metadata["workspace"]}u\n',
    )
    return preamble


@wp.func_native(r"""
    float axes[6] = {axis[0], axis[1], axis[2], axis[3], axis[4], axis[5]};
    float pos[3] = {point[0], point[1], point[2]};
    float root[3] = {center[0], center[1], center[2]};
    float frame[9] = {normal[0], normal[1], normal[2], tangent1[0], tangent1[1], tangent1[2],
                      tangent2[0], tangent2[1], tangent2[2]};
    float friction[2] = {friction1, friction2};
    float incoming[4] = {partial[0], partial[1], partial[2], partial[3]};
    float outgoing[8];
    alignas(8) unsigned char workspace[RMC_CONTACT_COLUMN_WORK];
    const void* inputs[] = {axes, pos, root, frame, friction, incoming, &speed, &negative_side, &pyramidal};
    void* outputs[] = {outgoing};
    const int failed = RMC_CONTACT_COLUMN(inputs, outputs, nullptr, workspace);
    wp::vec_t<8, wp::float32> result;
    for (int i = 0; i < 8; ++i)
        result[i] = failed ? nanf("") : outgoing[i];
    return result;
""")
def generated_column(
    axis: wp.spatial_vector,
    point: wp.vec3,
    center: wp.vec3,
    normal: wp.vec3,
    tangent1: wp.vec3,
    tangent2: wp.vec3,
    friction1: float,
    friction2: float,
    partial: wp.vec4,
    speed: float,
    negative_side: bool,
    pyramidal: bool,
) -> Vec8:
    """Call the checked Modelica coefficient and velocity reduction leaf."""


def jacobian_kernel(preamble, deterministic, max_records):
    options = {"enable_backward": False, "extra_build_options": wp.ModuleBuildOptions(extra_cuda_preamble=preamble)}
    if deterministic:
        options["deterministic"] = wp.DeterministicMode.RUN_TO_RUN
        options["deterministic_max_records"] = max_records

    # The launch and merged chain follow MuJoCo Warp 4.1.0 constraint.py.
    # Copyright 2025 The Newton Developers. SPDX-License-Identifier: Apache-2.0
    @wp.kernel(module="unique", module_options=options, grid_stride=False)
    def _contact_sparse_generated(
        body_rootid: wp.array[int], body_weldid: wp.array[int],
        body_dofnum: wp.array[int], body_dofadr: wp.array[int],
        dof_parentid: wp.array[int], geom_bodyid: wp.array[int],
        qvel: wp.array2d[float], subtree_com: wp.array2d[wp.vec3], cdof: wp.array2d[wp.spatial_vector],
        contact_address: wp.array2d[int], row_width: wp.array2d[int], row_address: wp.array2d[int],
        contact_capacity: int, contact_count: wp.array[int], dimension: wp.array[int],
        geom: wp.array[wp.vec2i], point: wp.array[wp.vec3], frame: wp.array2d[wp.vec3],
        friction: wp.array2d[float], world_of: wp.array[int], contact_stride: int,
        columns: wp.array3d[int], jacobian: wp.array3d[float], row_velocity: wp.array2d[float],
    ):
        tid = wp.tid()
        lane = tid % LANES
        for contact in range(tid / LANES, wp.min(contact_count[0], contact_capacity), contact_stride):
            first_row = contact_address[contact, 0]
            if first_row < 0:
                continue
            world = world_of[contact]
            width = row_width[world, first_row]
            if lane >= width:
                continue

            pair = geom[contact]
            body1 = body_weldid[geom_bodyid[pair[0]]]
            body2 = body_weldid[geom_bodyid[pair[1]]]
            center1 = subtree_com[world, body_rootid[body1]]
            center2 = subtree_com[world, body_rootid[body2]]
            dof1 = body_dofadr[body1] + body_dofnum[body1] - 1
            dof2 = body_dofadr[body2] + body_dofnum[body2] - 1
            dof1, dof2 = constraint._dof_chain_advance(dof_parentid, dof1, dof2, lane)

            partial = wp.vec4()
            for entry in range(lane, width, LANES):
                dof = wp.max(dof1, dof2)
                negative_side = dof1 == dof
                center = wp.where(negative_side, center1, center2)
                values = generated_column(
                    cdof[world, dof], point[contact], center,
                    frame[contact, 0], frame[contact, 1], frame[contact, 2],
                    friction[contact, 0], friction[contact, 1], partial, qvel[world, dof],
                    negative_side, dimension[contact] > 1,
                )
                for dim in range(ROWS):
                    row = contact_address[contact, dim]
                    if row >= 0:
                        address = row_address[world, row] + entry
                        columns[world, 0, address] = dof
                        jacobian[world, 0, address] = values[dim]
                        partial[dim] = values[ROWS + dim]
                if entry + LANES < width:
                    dof1, dof2 = constraint._dof_chain_advance(dof_parentid, dof1, dof2, LANES)

            for dim in range(ROWS):
                row = contact_address[contact, dim]
                if row >= 0:
                    wp.atomic_add(row_velocity, world, row, partial[dim])

    return _contact_sparse_generated


class ContactJacobianStage:
    def __init__(self, model, data, preamble, report):
        if (model.nv != 61 or model.opt.cone != ConeType.PYRAMIDAL or not model.is_sparse
                or model.nmaxpyramid != ROWS or model.nflex or model.flg_surfacevel):
            raise RuntimeError("Expected the SONIC 089 rigid contact Jacobian")
        deterministic = bool(model.opt.deterministic & DeterminismType.ATOMICS)
        device = data.qvel.device
        passes = min(data.naconmax, 1024 * device.sm_count)
        max_records = ((data.naconmax + passes - 1) // passes) * ROWS if deterministic else 0
        self.deterministic = deterministic
        self.grid = passes * LANES
        self.block = model.block_dim.contact_jac_sparse
        reference, = [n for n in report["kernel_launches"] if n["kernel"].startswith("_efc_contact_jac_sparse__")]
        if self.block != reference["blockX"] or (data.nworld == report["worlds"]
                and (self.grid + self.block - 1) // self.block != reference["gridX"]):
            raise RuntimeError("Unexpected Warp contact Jacobian launch geometry")
        self.original = constraint._efc_contact_jac_sparse(ConeType.PYRAMIDAL, ROWS, max_records, deterministic)
        self.generated = jacobian_kernel(preamble.read_text(), deterministic, max_records)
        wp.load_module(module=self.generated.module, device=device, block_dim=self.block)

    @contextmanager
    def replace(self):
        original_launch = wp.launch

        def dispatch(kernel, *args, **kwargs):
            if kernel is self.original:
                self.validate_launch(kwargs)
                kernel = self.generated
            return original_launch(kernel, *args, **kwargs)

        with patch.object(wp, "launch", dispatch):
            yield

    def validate_launch(self, kwargs):
        if kwargs["dim"] != self.grid or kwargs["block_dim"] != self.block:
            raise RuntimeError("Sparse contact Jacobian launch changed")


def active_jacobian(inputs):
    rows = inputs[9].numpy()
    count = min(inputs[12], int(inputs[13].numpy()[0]))
    world = inputs[19].numpy()[:count]
    in_use = rows[:count, :ROWS] >= 0
    world, row = np.broadcast_to(world[:, None], in_use.shape)[in_use], rows[:count, :ROWS][in_use]
    width = inputs[10].numpy()[world, row]
    address = inputs[11].numpy()[world, row]
    entry = np.arange(max(width, default=0))
    valid = entry[None, :] < width[:, None]
    indices = np.broadcast_to(world[:, None], valid.shape)[valid]
    packed = (address[:, None] + entry)[valid]
    return (world, row), (indices, np.zeros_like(indices), packed)


def verify(preamble, report, model, worlds, deterministic):
    engine, data = gpu_data(model, start_state(model, "collision"), worlds)
    if deterministic:
        engine.opt.deterministic = DeterminismType.ALL
    stage = ContactJacobianStage(engine, data, preamble, report)
    original_launch = wp.launch
    total_entries = 0
    total_rows = 0
    max_velocity_error = 0.0
    calls = 0
    rng = np.random.default_rng(157)

    def dispatch(kernel, *args, **kwargs):
        nonlocal calls, total_entries, total_rows, max_velocity_error
        if kernel is not stage.original:
            return original_launch(kernel, *args, **kwargs)
        stage.validate_launch(kwargs)
        inputs, outputs = kwargs["inputs"], kwargs["outputs"]
        copies = [wp.clone(output) for output in outputs]
        original_launch(stage.generated, *args, **dict(kwargs, outputs=copies))
        reference = original_launch(kernel, *args, **kwargs)
        rows, columns = active_jacobian(inputs)
        for got, want, name in zip(copies[:2], outputs[:2], ("column indices", "Jacobian values"), strict=True):
            np.testing.assert_array_equal(got.numpy()[columns].view(np.uint32),
                                          want.numpy()[columns].view(np.uint32), err_msg=name)
        velocity = copies[2].numpy()[rows]
        expected = outputs[2].numpy()[rows]
        if deterministic:
            np.testing.assert_array_equal(velocity.view(np.uint32), expected.view(np.uint32))
        else:
            # Fast atomic updates can use a different ordering. Scale the allowed
            # rounding error by the sum of absolute products for each row.
            speeds = inputs[6].numpy()
            dof = outputs[0].numpy()[columns]
            coeff = outputs[1].numpy()[columns]
            widths = inputs[10].numpy()[rows]
            products = np.abs(coeff.astype(np.float64) * speeds[columns[0], dof])
            magnitudes = np.zeros_like(expected, dtype=np.float64)
            np.add.at(magnitudes, np.repeat(np.arange(len(widths)), widths), products)
            if (np.abs(velocity - expected) > 16 * np.finfo(np.float32).eps * magnitudes).any():
                raise AssertionError("Atomic contact-velocity reduction exceeds the Float32 rounding bound")
        max_velocity_error = max(max_velocity_error, float(np.max(np.abs(velocity - expected), initial=0)))
        total_entries += columns[0].size
        total_rows += rows[0].size
        calls += 1
        return reference

    with patch.object(wp, "launch", dispatch):
        for step in range(STEPS):
            if step % 4 == 0:
                control = rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)
                wp.copy(data.ctrl, wp.array(control))
            mjw.step(engine, data)
    if calls != STEPS or not total_entries:
        raise RuntimeError("Expected the sparse contact Jacobian in every step")
    return dict(worlds=worlds, steps=STEPS, deterministic=deterministic, active_rows=total_rows,
                bit_exact_columns=total_entries, bit_exact_coefficients=total_entries,
                max_row_velocity_error=max_velocity_error, grid=(stage.grid + stage.block - 1) // stage.block,
                threads=stage.block)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("deployment", type=Path)
    parser.add_argument("xml", type=Path)
    parser.add_argument("--preamble", type=Path)
    parser.add_argument("--worlds", type=int)
    parser.add_argument("--deterministic", action="store_true")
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
        print(json.dumps(verify(preamble, report, load(args.xml.resolve()), worlds, args.deterministic)), flush=True)


if __name__ == "__main__":
    main()
