# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation
"""Replay contact and constraint ordering with generated Float32 keys."""

import argparse
from contextlib import contextmanager
from dataclasses import fields, replace
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import sort
from mujoco_warp._src.types import ConeType, ConstraintType, DeterminismType
import numpy as np
import warp as wp

from constraint_primary_warp import (
    emit_preamble as emit_primary_preamble,
    overflow_probe,
    primary_kernel,
    pyramidal_row_count,
    rows_within_capacity,
)
from cuda_replay import emit_cuda
from reference import STEPS, check_gpu_versions, gpu_data, load, self_contact_state

BLOCK = 256


def emit_preamble(args):
    fixture = Path(__file__).with_name("Agibot089ContactOrder.mo")
    template = fixture.with_name("warp_contact_key.cuh.jinja").read_text()
    generated = emit_cuda(args, fixture, "agibot-089-contact-order", {"contact_order.cuh": template})
    return generated / "contact_order.cuh"


@wp.func_native("RMC_CONTACT_ORDER_KEY(bits);")
def generated_float_key(bits: wp.uint32) -> wp.uint32:
    """Call the Modelica ordering key with the Float32 bits intact."""


# Array routing and placement follow MuJoCo Warp 4.1.0 sort.py.
# Copyright 2025 The Newton Developers. SPDX-License-Identifier: Apache-2.0
@wp.func
def _contact_less_generated(keys: sort._ContactKeys, worldid: int, a: int, b: int) -> bool:
    if keys.worldid[a] != keys.worldid[b]:
        return keys.worldid[a] < keys.worldid[b]
    ga = keys.geom[a]
    gb = keys.geom[b]
    for i in range(2):
        if ga[i] != gb[i]:
            return ga[i] < gb[i]
    # Rigid writers do not initialize flex feature fields; ignore those slots when geom >= 0.
    if (ga[0] < 0 or ga[1] < 0) and keys.flex.shape[0] > 0:
        for i in range(2):
            if ga[i] < 0 and keys.flex[a][i] != keys.flex[b][i]:
                return keys.flex[a][i] < keys.flex[b][i]
        for i in range(2):
            if ga[i] < 0 and keys.elem[a][i] != keys.elem[b][i]:
                return keys.elem[a][i] < keys.elem[b][i]
        for i in range(2):
            if ga[i] < 0 and keys.vert[a][i] != keys.vert[b][i]:
                return keys.vert[a][i] < keys.vert[b][i]
    for i in range(3):
        if keys.pos[a, i] != keys.pos[b, i]:
            return generated_float_key(keys.pos[a, i]) < generated_float_key(keys.pos[b, i])
    for i in range(3):
        for j in range(3):
            if keys.frame[a, i, j] != keys.frame[b, i, j]:
                return generated_float_key(keys.frame[a, i, j]) < generated_float_key(keys.frame[b, i, j])
    if keys.dist[a] != keys.dist[b]:
        return generated_float_key(keys.dist[a]) < generated_float_key(keys.dist[b])
    if keys.dim[a] != keys.dim[b]:
        return keys.dim[a] < keys.dim[b]
    if keys.type[a] != keys.type[b]:
        return keys.type[a] < keys.type[b]
    if keys.includemargin[a] != keys.includemargin[b]:
        return generated_float_key(keys.includemargin[a]) < generated_float_key(keys.includemargin[b])
    for i in range(5):
        if keys.friction[a, i] != keys.friction[b, i]:
            return generated_float_key(keys.friction[a, i]) < generated_float_key(keys.friction[b, i])
    for i in range(2):
        if keys.solref[a, i] != keys.solref[b, i]:
            return generated_float_key(keys.solref[a, i]) < generated_float_key(keys.solref[b, i])
    for i in range(2):
        if keys.solreffriction[a, i] != keys.solreffriction[b, i]:
            return generated_float_key(keys.solreffriction[a, i]) < generated_float_key(keys.solreffriction[b, i])
    for i in range(5):
        if keys.solimp[a, i] != keys.solimp[b, i]:
            return generated_float_key(keys.solimp[a, i]) < generated_float_key(keys.solimp[b, i])
    if keys.adhesion[a] != keys.adhesion[b]:
        return generated_float_key(keys.adhesion[a]) < generated_float_key(keys.adhesion[b])
    for i in range(3):
        if keys.surfacevel[a, i] != keys.surfacevel[b, i]:
            return generated_float_key(keys.surfacevel[a, i]) < generated_float_key(keys.surfacevel[b, i])
    return keys.geomcollisionid[a] < keys.geomcollisionid[b]


@wp.func
def _constraint_less_generated(keys: sort._ConstraintKeys, worldid: int, a: int, b: int) -> bool:
    ka = keys.primary[worldid, a]
    kb = keys.primary[worldid, b]
    for i in range(4):
        if ka[i] != kb[i]:
            return ka[i] < kb[i]

    # Equal type/id is not sufficient for flex edges. Compare actual Jacobian rows, not their atomic
    # allocation addresses. Equality group and contact components were already distinguished above.
    if keys.J_rownnz.shape[1] > 0:
        na = keys.J_rownnz[worldid, a]
        nb = keys.J_rownnz[worldid, b]
        aa = keys.J_rowadr[worldid, a]
        ab = keys.J_rowadr[worldid, b]
        for i in range(wp.min(na, nb)):
            ca = keys.J_colind[worldid, 0, aa + i]
            cb = keys.J_colind[worldid, 0, ab + i]
            if ca != cb:
                return ca < cb
            if keys.J[worldid, 0, aa + i] != keys.J[worldid, 0, ab + i]:
                return generated_float_key(keys.J[worldid, 0, aa + i]) < generated_float_key(keys.J[worldid, 0, ab + i])
        if na != nb:
            return na < nb
    else:
        for i in range(keys.nv):
            if keys.J[worldid, a, i] != keys.J[worldid, b, i]:
                return generated_float_key(keys.J[worldid, a, i]) < generated_float_key(keys.J[worldid, b, i])

    if keys.pos[worldid, a] != keys.pos[worldid, b]:
        return generated_float_key(keys.pos[worldid, a]) < generated_float_key(keys.pos[worldid, b])
    if keys.margin[worldid, a] != keys.margin[worldid, b]:
        return generated_float_key(keys.margin[worldid, a]) < generated_float_key(keys.margin[worldid, b])
    if keys.D[worldid, a] != keys.D[worldid, b]:
        return generated_float_key(keys.D[worldid, a]) < generated_float_key(keys.D[worldid, b])
    if keys.vel[worldid, a] != keys.vel[worldid, b]:
        return generated_float_key(keys.vel[worldid, a]) < generated_float_key(keys.vel[worldid, b])
    if keys.aref[worldid, a] != keys.aref[worldid, b]:
        return generated_float_key(keys.aref[worldid, a]) < generated_float_key(keys.aref[worldid, b])
    if keys.frictionloss[worldid, a] != keys.frictionloss[worldid, b]:
        return generated_float_key(keys.frictionloss[worldid, a]) < generated_float_key(keys.frictionloss[worldid, b])
    return False


@wp.kernel(module="unique", grid_stride=False)
def _contact_place_generated(
    count: wp.array[int], keys: sort._ContactKeys, offsets: wp.array[int], sizes: wp.array[int],
    sources: wp.array[int], rows: sort._ContactRows, output: sort._ContactRows,
):
    slot = wp.tid()
    if slot >= wp.min(count[0], sources.shape[0]):
        return
    bucket = sort._contact_bucket(keys.worldid[slot], offsets.shape[0])
    start = offsets[bucket]
    rank = start
    source = sources[slot]
    for other in range(start, start + sizes[bucket]):
        if other != slot:
            if sources[other] < source:
                if not _contact_less_generated(keys, 0, slot, other):
                    rank += 1
            elif _contact_less_generated(keys, 0, other, slot):
                rank += 1
    sort._move_contact(rows, slot, rank, output)


@wp.kernel(module="unique", grid_stride=False)
def _contact_unsorted_generated(count: wp.array[int], keys: sort._ContactKeys, unsorted: wp.array[int]):
    contact = wp.tid()
    if contact > 0 and contact < wp.min(count[0], keys.worldid.shape[0]):
        if _contact_less_generated(keys, 0, contact, contact - 1):
            unsorted[0] = count[0]


# Array routing follows MuJoCo Warp 4.1.0 sort.py, Copyright 2025 The Newton Developers.
@wp.kernel(module="unique", grid_stride=False)
def _contact_row_rank_generated(
    opt_cone: int,
    nefc_in: wp.array[int],
    contact_dim_in: wp.array[int],
    contact_efc_address_in: wp.array2d[int],
    contact_worldid_in: wp.array[int],
    efc_type_in: wp.array2d[int],
    efc_id_in: wp.array2d[int],
    njmax_in: int,
    njmax_nnz_in: int,
    nacon_in: wp.array[int],
    keys_in: sort._ContactKeys,
    nnz_in: wp.array[int],
    unsorted_in: wp.array[int],
    rank_out: wp.array[int],
):
    conid = wp.tid()
    ncon = wp.min(nacon_in[0], rank_out.shape[0])
    if conid >= ncon:
        return
    if unsorted_in[0] == 0:
        rank_out[conid] = conid
        return
    rank_out[conid] = -1
    worldid = contact_worldid_in[conid]
    if worldid < 0 or worldid >= nefc_in.shape[0]:
        return
    count = nefc_in[worldid]
    count = rows_within_capacity(count, count, njmax_in)
    if nnz_in.shape[0] > 0:
        count = rows_within_capacity(count, nnz_in[worldid], njmax_nnz_in)
    nrow = contact_dim_in[conid]
    if opt_cone == int(ConeType.PYRAMIDAL):
        nrow = pyramidal_row_count(nrow)
    rows = int(0)
    for i in range(wp.min(nrow, contact_efc_address_in.shape[1])):
        row = contact_efc_address_in[conid, i]
        if row >= 0 and row < count:
            if efc_type_in[worldid, row] >= int(ConstraintType.CONTACT_FRICTIONLESS) and efc_id_in[worldid, row] == conid:
                rows += 1
    if rows == 0:
        return
    rank = int(0)
    previous = int(-1)
    before = int(0)
    for row in range(count):
        if efc_type_in[worldid, row] >= int(ConstraintType.CONTACT_FRICTIONLESS):
            other = efc_id_in[worldid, row]
            if other != previous:
                previous = other
                before = 0
                if other != conid and other >= 0 and other < ncon:
                    if contact_worldid_in[other] == worldid:
                        if other < conid:
                            if not _contact_less_generated(keys_in, worldid, conid, other):
                                before = 1
                        elif _contact_less_generated(keys_in, worldid, other, conid):
                            before = 1
            rank += before
    rank_out[conid] = rank


class ContactOrderStage:
    def __init__(self, model, data, preamble, report, primary=None):
        if model.nflex or not 0 < data.njmax <= 2147483647 or model.nmaxcondim > 6:
            raise RuntimeError("Expected rigid contacts and constraint rows within the checked word ABI")
        self.original = (
            sort._contact_place, sort._contact_unsorted, sort._rank(sort._contact_less), sort._merge(sort._contact_less),
            sort._rank(sort._constraint_less), sort._merge(sort._constraint_less),
        )
        self.generated = (
            _contact_place_generated, _contact_unsorted_generated,
            sort._rank(_contact_less_generated), sort._merge(_contact_less_generated),
            sort._rank(_constraint_less_generated), sort._merge(_constraint_less_generated),
        )
        capacity = data.naconmax
        self.dimensions = (capacity,) * 2 + ((1, capacity),) * 2 + ((data.nworld, data.njmax),) * 2
        grid = (capacity + BLOCK - 1) // BLOCK
        short_rank = data.njmax <= sort._ROW_RANK_NJMAX
        prefixes = ("_contact_unsorted_",)
        if capacity <= sort._BUCKET_NCONMAX * data.nworld:
            prefixes += ("_contact_place_",)
        if short_rank:
            if primary is None:
                raise RuntimeError("The row-rank launch requires the generated constraint arithmetic")
            prefixes += ("_contact_row_rank_",)
        for prefix in prefixes:
            launches = [item for item in report["kernel_launches"] if item["kernel"].startswith(prefix)]
            if not launches or any(item["blockX"] != BLOCK or (
                data.nworld == report["worlds"] and item["gridX"] != grid
            ) for item in launches):
                raise RuntimeError(f"Unexpected Warp deployment for {prefix}")
        options = wp.ModuleBuildOptions(extra_cuda_preamble=preamble.read_text())
        for kernel in self.generated:
            wp.set_module_options({"extra_build_options": options}, module=kernel.module)
            wp.load_module(module=kernel.module, device=data.qacc.device, block_dim=BLOCK)
        if short_rank:
            options = wp.ModuleBuildOptions(extra_cuda_preamble=preamble.read_text() + primary.read_text())
            wp.set_module_options({"extra_build_options": options}, module=_contact_row_rank_generated.module)
            wp.load_module(module=_contact_row_rank_generated.module, device=data.qacc.device, block_dim=BLOCK)
            self.original += (sort._contact_row_rank,)
            self.generated += (_contact_row_rank_generated,)
            self.dimensions += (capacity,)
        if primary is not None:
            original, generated, shape = primary_kernel(model, data, primary, report)
            self.original += (original,)
            self.generated += (generated,)
            self.dimensions += (shape,)

    @contextmanager
    def replace(self):
        launch = wp.launch

        def dispatch(kernel, *args, **kwargs):
            if kernel in self.original:
                index = self.original.index(kernel)
                if kwargs["dim"] != self.dimensions[index] or kwargs.get("block_dim", BLOCK) != BLOCK:
                    raise RuntimeError(f"Unexpected contact sort launch for {kernel.key}")
                kernel = self.generated[index]
            return launch(kernel, *args, **kwargs)

        with patch.object(wp, "launch", dispatch):
            yield


def compare_contact_sort(data, stage, original):
    names = [field.name for field in fields(data.contact)]
    candidate = replace(data, contact=replace(data.contact, **{
        name: wp.clone(getattr(data.contact, name)) for name in names
    }))
    with stage.replace():
        original(candidate)
    original(data)
    count = min(int(data.nacon.numpy()[0]), data.naconmax)
    for name in names:
        expected, actual = (getattr(d.contact, name).numpy().view(np.uint32) for d in (data, candidate))
        np.testing.assert_array_equal(actual, expected, err_msg=f"sorted contact {name}")
    return count


def contact_row_rank_probe(data):
    # One world's active rows exercise signed zero, stable ties, and a contact
    # contributing two rows. Two contacts must stay outside the permutation.
    samples = {
        field.name: wp.zeros_like(getattr(data.contact, field.name))
        for field in fields(data.contact)
    }
    positions = np.zeros((data.naconmax, 3), dtype=np.float32)
    positions[1:3, 0] = -0.0
    samples["pos"] = wp.array(positions, dtype=wp.vec3)
    keys = sort._contact_keys(replace(data.contact, **samples))
    dimensions = wp.array([3, 3, 1, 1, 1], dtype=int)
    addresses = wp.array([[0, 1, -1, -1], [2, 3, -1, -1], [4, -1, -1, -1],
                          [-1, -1, -1, -1], [-1, -1, -1, -1]], dtype=int)
    world_ids = wp.array([0, 0, 0, 0, 1], dtype=int)
    row_types = wp.full((1, 5), int(ConstraintType.CONTACT_PYRAMIDAL), dtype=int)
    row_ids = wp.array([[0, 0, 1, 1, 2]], dtype=int)
    count = wp.array([5], dtype=int)
    inputs = [int(ConeType.PYRAMIDAL), count, dimensions, addresses, world_ids, row_types,
              row_ids, 5, 0, count, keys, wp.empty(0, dtype=int)]
    for order, expected in ((0, [0, 1, 2, 3, 4, -99]), (5, [3, 0, 2, -1, -1, -99])):
        for kernel in (sort._contact_row_rank, _contact_row_rank_generated):
            rank = wp.full(6, -99, dtype=int)
            wp.launch(kernel, dim=rank.size, inputs=[*inputs, wp.array([order], dtype=int)], outputs=[rank])
            np.testing.assert_array_equal(rank.numpy(), expected, err_msg=kernel.key)


def float_key_probe(data, stage):
    # Make all preceding fields equal for pairs that differ in each Float32 key component.
    float_fields = (
        "pos", "frame", "dist", "includemargin", "friction", "solref", "solreffriction", "solimp", "adhesion",
        "surfacevel",
    )
    names = [field.name for field in fields(data.contact)]
    values = {name: np.zeros_like(getattr(data.contact, name).numpy()) for name in names}
    patterns = (
        (0, 0x80000000), (0x7fc00002, 0x7fc00001), (0xffc00001, 0xffc00002),
        (0x7f800000, 0x7fc00000), (0xff800000, 0xffc00000), (0xc0000000, 0xc0400000),
    )
    count = 0
    for name in float_fields:
        words = values[name].view(np.uint32).reshape((data.naconmax, -1))
        for component in range(words.shape[1]):
            for left, right in patterns:
                # A unique geom pair makes this the first differing field of each pair.
                values["geom"][count:count + 2, 0] = count // 2
                words[count:count + 2, component] = left, right
                count += 2
    # The row address is payload only. Distinct addresses expose a stability violation on ties.
    count += 4
    values["efc_address"][:count, 0] = np.arange(count)
    for name, value in values.items():
        array = getattr(data.contact, name)
        if array.size:
            wp.copy(array, wp.array(value, dtype=array.dtype))
    data.nacon.fill_(count)
    keys = sort._contact_keys(data.contact)
    expected_count, actual_count = (wp.zeros(1, dtype=int), wp.zeros(1, dtype=int))
    wp.launch(sort._contact_unsorted, dim=data.naconmax, inputs=[data.nacon, keys], outputs=[expected_count])
    with stage.replace():
        wp.launch(sort._contact_unsorted, dim=data.naconmax, inputs=[data.nacon, keys], outputs=[actual_count])
    np.testing.assert_equal(expected_count.numpy()[0], count)
    np.testing.assert_array_equal(actual_count.numpy(), expected_count.numpy())
    expected = sort.contact_permutation(data)
    with stage.replace():
        actual = sort.contact_permutation(data)
    np.testing.assert_array_equal(actual.numpy(), expected.numpy(), err_msg="contact permutation on raw Float32 keys")
    return compare_contact_sort(data, stage, sort.contacts)


def constraint_key_probe(data, stage):
    # Adjacent equal-primary pairs differ at one sparse Jacobian or scalar key.
    count = 20
    shape = (data.nworld, data.njmax)
    active = np.zeros(data.nworld, dtype=np.int32)
    active[0] = count
    counts = wp.array(active)
    primary = np.zeros((*shape, 4), dtype=np.int32)
    primary[0, :count, 0] = np.repeat(np.arange(count // 2), 2)
    row_width = np.zeros(shape, dtype=np.int32)
    row_width[0, :count] = 1
    row_width[0, 4] = 2
    row_address = np.zeros(shape, dtype=np.int32)
    row_address[0, :count] = 2 * np.arange(count)
    columns = np.zeros(data.efc.J_colind.shape, dtype=np.int32)
    columns[0, 0, 0] = 1
    jacobian = np.zeros(data.efc.J.shape, dtype=np.uint32)
    jacobian[0, 0, 6] = 0x80000000
    keys = sort._ConstraintKeys()
    keys.primary = wp.array(primary, dtype=wp.vec4i)
    keys.J_rownnz, keys.J_rowadr = wp.array(row_width), wp.array(row_address)
    keys.J_colind, keys.J = wp.array(columns), wp.array(jacobian)
    keys.nv = data.qvel.shape[1]
    for pair, name in enumerate(("pos", "margin", "D", "vel", "aref", "frictionloss"), start=3):
        values = np.zeros(shape, dtype=np.uint32)
        values[0, 2 * pair] = 0x7fc00002
        values[0, 2 * pair + 1] = 0x7fc00001
        setattr(keys, name, wp.array(values))
    expected_inverse, actual_inverse = (wp.empty(shape, dtype=int), wp.empty(shape, dtype=int))
    expected = sort.permutation(counts, data.njmax, keys, sort._constraint_less, expected_inverse)
    with stage.replace():
        actual = sort.permutation(counts, data.njmax, keys, sort._constraint_less, actual_inverse)
    np.testing.assert_array_equal(actual.numpy(), expected.numpy())
    np.testing.assert_array_equal(actual_inverse.numpy(), expected_inverse.numpy())
    # Every pair changes order except the last, whose identical keys preserve input order.
    order = np.arange(count, dtype=np.int32)
    order[:18] = order[:18].reshape((-1, 2))[:, ::-1].flatten()
    np.testing.assert_array_equal(actual.numpy()[0, :count], order)
    return count


def verify(preamble, report, model, worlds, primary=None):
    engine, data = gpu_data(model, self_contact_state(model), worlds)
    engine.opt.deterministic = DeterminismType.CONTACTS | DeterminismType.CONSTRAINT
    stage = ContactOrderStage(engine, data, preamble, report, primary)
    original = sort.contacts
    launch = wp.launch
    count = 0
    calls = 0
    row_calls = 0
    row_indices = 0
    primary_calls = 0
    primary_values = 0

    def checked_contacts(operand):
        nonlocal count, calls
        count += compare_contact_sort(operand, stage, original)
        calls += 1

    def checked_constraint_permutation(kernel, *args, **kwargs):
        nonlocal row_calls, row_indices, primary_calls, primary_values
        if kernel not in stage.original[4:]:
            return launch(kernel, *args, **kwargs)
        index = stage.original.index(kernel)
        outputs = kwargs["outputs"]
        candidate = [wp.clone(output) for output in outputs]
        launch(stage.generated[index], *args, **dict(kwargs, outputs=candidate))
        result = launch(kernel, *args, **kwargs)
        compared = 0
        for expected, actual in zip(outputs, candidate):
            bits = actual.numpy().view(np.uint32)
            np.testing.assert_array_equal(bits, expected.numpy().view(np.uint32), err_msg=kernel.key)
            compared += bits.size
        if kernel == sort._constraint_primary:
            primary_calls += 1
            primary_values += compared
        else:
            row_calls += 1
            row_indices += compared
        return result

    rng = np.random.default_rng(157)
    with patch.object(sort, "contacts", checked_contacts), patch.object(wp, "launch", checked_constraint_permutation):
        for step in range(STEPS):
            if step % 4 == 0:
                wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
            mjw.step(engine, data)
    if calls != STEPS or count == 0:
        raise RuntimeError(f"Expected a populated contact sort per step, got {calls} launches and {count} contacts")
    if row_calls < STEPS:
        raise RuntimeError("Expected constraint permutations on each step")
    if primary is not None and primary_calls != STEPS:
        raise RuntimeError(f"Expected one primary constraint key launch per step, got {primary_calls}")
    if primary is not None:
        overflow_probe()
    probe_count = float_key_probe(data, stage)
    row_probe_count = constraint_key_probe(data, stage)
    return dict(worlds=worlds, steps=STEPS, bit_exact_contact_records=count, probe_contacts=probe_count,
                constraint_launches=row_calls, constraint_indices=row_indices, probe_constraint_rows=row_probe_count,
                primary_launches=primary_calls, primary_values=primary_values,
                grid=(data.naconmax + BLOCK - 1) // BLOCK, block=BLOCK)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("deployment", type=Path, nargs="?")
    parser.add_argument("xml", type=Path, nargs="?")
    parser.add_argument("--preamble", type=Path)
    parser.add_argument("--primary-preamble", type=Path)
    parser.add_argument("--emit-primary", action="store_true", help="Generate and replay the primary constraint keys")
    parser.add_argument("--export-only", action="store_true", help="Generate both ordering preambles without a replay")
    parser.add_argument("--worlds", type=int)
    args = parser.parse_args()
    if args.primary_preamble is not None and args.emit_primary:
        parser.error("--primary-preamble and --emit-primary are alternatives")
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    primary_args = argparse.Namespace(**(vars(args) | {"output": args.output / "primary"}))
    if args.export_only:
        print(emit_preamble(args))
        print(emit_primary_preamble(primary_args))
        return
    if args.deployment is None or args.xml is None:
        parser.error("Replay requires the Warp deployment report and the AgiBot XML")
    check_gpu_versions()
    report = json.loads(args.deployment.read_text())
    worlds = report["worlds"] if args.worlds is None else args.worlds
    if worlds < 5 or report["fixture"]["cuda_sm"] != 86:
        parser.error("Expected at least five worlds for the contact probes and the pinned sm86 report")
    with wp.ScopedDevice("cuda:0"):
        preamble = args.preamble if args.preamble is not None else emit_preamble(args)
        primary = args.primary_preamble
        if args.emit_primary:
            primary = emit_primary_preamble(primary_args)
        print(json.dumps(verify(preamble, report, load(args.xml.resolve()), worlds, primary)), flush=True)


if __name__ == "__main__":
    main()
