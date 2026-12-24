# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation
"""Bind generated constraint key arithmetic to the captured CUDA launch."""

from pathlib import Path

from mujoco_warp._src import sort, types
import numpy as np
import warp as wp

from cuda_replay import emit_cuda


def emit_preamble(args):
    fixture = Path(__file__).with_name("Agibot089ConstraintOrder.mo")
    expressions = fixture.with_name("warp_value_expressions.jinja").read_text()
    wrapper = fixture.with_name("warp_constraint_order.cuh.jinja").read_text()
    generated = emit_cuda(args, fixture, "agibot-089-primary-keys", {"constraint_order.cuh": expressions + wrapper},
                          integer_deployment="word")
    return generated / "constraint_order.cuh"


@wp.func_native("return rumoca_rows_within_capacity(rows, used, capacity);")
def rows_within_capacity(rows: int, used: int, capacity: int) -> int:
    """Evaluate a generated capacity check."""


@wp.func_native("return rumoca_pyramidal_row_count(dimension);")
def pyramidal_row_count(dimension: int) -> int:
    """Evaluate the generated contact width."""


@wp.func_native("return rumoca_previous_group_row(row, preceding);")
def previous_group_row(row: int, preceding: int) -> int:
    """Evaluate the generated sequence offset."""


# The launch ABI and sparse array routing follow MuJoCo Warp 4.1.0 sort.py.
# Copyright 2025 The Newton Developers.
@wp.kernel(module="unique", grid_stride=False)
def constraint_primary(
    opt_cone: int,
    eq_type: wp.array[int],
    nefc_in: wp.array[int],
    contact_dim_in: wp.array[int],
    contact_efc_address_in: wp.array2d[int],
    contact_worldid_in: wp.array[int],
    efc_type_in: wp.array2d[int],
    efc_id_in: wp.array2d[int],
    efc_jtdaj_nblock_in: wp.array[int],
    njmax_in: int,
    njmax_nnz_in: int,
    nacon_in: wp.array[int],
    nnz_in: wp.array[int],
    rank_in: wp.array[int],
    efc_Jqvel_out: wp.array2d[float],
    count_out: wp.array[int],
    nblock_out: wp.array[int],
    keys_out: wp.array2d[wp.vec4i],
):
    worldid, row = wp.tid()
    count = nefc_in[worldid]
    count = rows_within_capacity(count, count, njmax_in)
    if nnz_in.shape[0] > 0:
        count = rows_within_capacity(count, nnz_in[worldid], njmax_nnz_in)
    if row == 0:
        count_out[worldid] = count
        if nblock_out.shape[0] > 0:
            nblock_out[worldid] = wp.where(count > 0, efc_jtdaj_nblock_in[worldid], 0)
    if row >= count:
        return
    row_type = efc_type_in[worldid, row]
    id = efc_id_in[worldid, row]
    if row_type < int(types.ConstraintType.CONTACT_FRICTIONLESS):
        efc_Jqvel_out[worldid, row] = 0.0
    subtype = int(0)
    component = int(0)
    if row_type == int(types.ConstraintType.EQUALITY):
        subtype = eq_type[id]
        if subtype == int(types.EqType.CONNECT) or subtype == int(types.EqType.WELD) or subtype == int(types.EqType.FLEXSTRAIN):
            while row > component:
                previous = previous_group_row(row, component)
                if efc_type_in[worldid, previous] != row_type or efc_id_in[worldid, previous] != id:
                    break
                component += 1
    elif row_type == int(types.ConstraintType.LIMIT_JOINT) or row_type == int(types.ConstraintType.LIMIT_TENDON):
        if row > 0 and efc_type_in[worldid, row - 1] == row_type and efc_id_in[worldid, row - 1] == id:
            component = 1
    elif row_type >= int(types.ConstraintType.CONTACT_FRICTIONLESS):
        if id >= 0 and id < wp.min(nacon_in[0], rank_in.shape[0]):
            if contact_worldid_in[id] == worldid and rank_in[id] >= 0:
                nrow = contact_dim_in[id]
                if opt_cone == int(types.ConeType.PYRAMIDAL):
                    nrow = pyramidal_row_count(nrow)
                for i in range(wp.min(nrow, contact_efc_address_in.shape[1])):
                    if contact_efc_address_in[id, i] == row:
                        id = rank_in[id]
                        component = i
                        break
    keys_out[worldid, row] = wp.vec4i(row_type, subtype, id, component)


def primary_kernel(model, data, preamble, report):
    block = 256
    shape = data.nworld, data.njmax
    # Rigid contact producers take dimensions from the geometry or pair table.
    if model.nflex or model.nmaxcondim > 6 or not 0 < data.njmax <= 2147483647:
        raise RuntimeError("Constraint row indices or rigid contact dimensions exceed the checked word ABI")
    launches = [item for item in report["kernel_launches"] if item["kernel"].startswith("_constraint_primary_")]
    grid = (shape[0] * shape[1] + block - 1) // block
    if not launches or any(item["blockX"] != block or (
        data.nworld == report["worlds"] and item["gridX"] != grid
    ) for item in launches):
        raise RuntimeError("Unexpected Warp deployment for primary constraint keys")
    options = wp.ModuleBuildOptions(extra_cuda_preamble=preamble.read_text())
    wp.set_module_options({"extra_build_options": options}, module=constraint_primary.module)
    wp.load_module(module=constraint_primary.module, device=data.qacc.device, block_dim=block)
    return sort._constraint_primary, constraint_primary, shape


def overflow_probe():
    """Overflow in either buffer suppresses the key and velocity writes."""
    shape = (3, 4)
    joint = int(types.ConstraintType.LIMIT_JOINT)
    empty = wp.empty(0, dtype=int)
    inputs = [
        int(types.ConeType.PYRAMIDAL), empty,
        wp.array([2, 5, 2], dtype=int), empty, wp.empty((0, 0), dtype=int), empty,
        wp.full(shape, joint, dtype=int), wp.zeros(shape, dtype=int),
        wp.full(shape[0], 1, dtype=int), shape[1], 3, wp.zeros(1, dtype=int),
        wp.array([2, 0, 4], dtype=int), empty,
    ]
    velocity = wp.full(shape, 1.0, dtype=float)
    counts = wp.full(shape[0], -1, dtype=int)
    blocks = wp.full(shape[0], -1, dtype=int)
    keys = wp.full(shape, wp.vec4i(-1, -1, -1, -1), dtype=wp.vec4i)
    wp.launch(constraint_primary, dim=shape, inputs=inputs, outputs=[velocity, counts, blocks, keys])
    np.testing.assert_array_equal(counts.numpy(), [2, 0, 0])
    np.testing.assert_array_equal(blocks.numpy(), [1, 0, 0])
    expected = np.ones(shape, dtype=np.float32)
    expected[0, :2] = 0
    np.testing.assert_array_equal(velocity.numpy(), expected)
    expected_keys = np.full((*shape, 4), -1, dtype=np.int32)
    expected_keys[0, :2] = [[joint, 0, 0, 0], [joint, 0, 0, 1]]
    np.testing.assert_array_equal(keys.numpy(), expected_keys)
