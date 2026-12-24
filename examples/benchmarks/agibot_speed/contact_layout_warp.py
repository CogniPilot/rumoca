"""Replay the generated SONIC 089 contact support and the reference sparse allocator."""

import argparse
from contextlib import contextmanager
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import constraint
from mujoco_warp._src.types import ConeType, ContactType, DeterminismType, SolverType
import numpy as np
import warp as wp

from cuda_replay import emit_cuda
from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

SOURCE = Path(__file__).resolve().parent
FIXTURE = "Agibot089ContactLayout"
BLOCK = 256


def emit_preamble(args):
    args.output = args.output.resolve()
    args.output.mkdir()
    generated = emit_cuda(
        args, SOURCE / (FIXTURE + ".mo"), "agibot-089-contact-layout",
        {"contact_layout.json": '{"owners": {{ typed_pure_calls.owners|tojson }}, '
                                '"workspace": {{ solve_blocks.lanes.workspace.lane_bytes }}}'},
    )
    metadata = json.loads((generated / "contact_layout.json").read_text())
    owner, = metadata["owners"]
    specs = [("integer", [61]), ("integer", []), ("integer", []), ("integer", []),
             ("real", []), ("real", []), ("boolean", [])]
    result, = owner["outputs"]
    if ([(arg["scalar"]["kind"], arg["dimensions"]) for arg in owner["inputs"]] != specs
            or result["value_type"]["dimensions"] != [2] or result["value_type"]["scalar"]["kind"] != "integer"):
        raise RuntimeError("Unexpected ABI for the generated contact allocation bounds")
    preamble = generated / "contact_layout.cuh"
    preamble.write_text(
        "namespace agibot_contact_layout {\n" + (generated / (FIXTURE + "_ode.cu")).read_text()
        + "\n}\n"
        + f'#define RMC_CONTACT_LAYOUT agibot_contact_layout::rumoca_pure_{owner["id"]}\n'
        + f'#define RMC_CONTACT_LAYOUT_WORK {metadata["workspace"]}u\n',
    )
    return preamble


@wp.func_native(r"""
    const int64_t a = first1, b = first2, dim = dimension;
    const void* inputs[] = {parent.data, &a, &b, &dim, &distance, &margin, &eligible};
    int64_t values[2];
    void* outputs[] = {values};
    alignas(8) unsigned char workspace[RMC_CONTACT_LAYOUT_WORK];
    const int failed = RMC_CONTACT_LAYOUT(inputs, outputs, nullptr, workspace);
    if (failed) {
        printf("SONIC 089 contact layout rejected an invalid DOF chain\n");
        return wp::vec2i(0, 0);
    }
    return wp::vec2i(static_cast<int>(values[0]), static_cast<int>(values[1]));
""")
def generated_layout(
    parent: wp.array[wp.int64], first1: int, first2: int, dimension: int,
    distance: float, margin: float, eligible: bool,
) -> wp.vec2i:
    """Evaluate the checked contact row and nonzero bounds."""


def layout_kernel(preamble):
    options = {"enable_backward": False, "extra_build_options": wp.ModuleBuildOptions(extra_cuda_preamble=preamble)}

    # Allocation follows MuJoCo Warp 4.1.0 constraint.py.
    # Copyright 2025 The Newton Developers. SPDX-License-Identifier: Apache-2.0
    @wp.kernel(module="unique", module_options=options, grid_stride=True)
    def _contact_layout_generated(
        body_weldid: wp.array[int], body_dofnum: wp.array[int], body_dofadr: wp.array[int],
        parent: wp.array[wp.int64], geom_bodyid: wp.array[int], row_capacity: int, nnz_capacity: int,
        contact_count: wp.array[int], distance: wp.array[float], dimension: wp.array[int],
        margin: wp.array[float], world_of: wp.array[int], geom: wp.array[wp.vec2i], contact_type: wp.array[int],
        nefc: wp.array[int], efc_address: wp.array2d[int], row_type: wp.array2d[int], row_id: wp.array2d[int],
        group_address: wp.array2d[int], group_width: wp.array2d[int], groups: wp.array[int],
        row_width: wp.array2d[int], row_address: wp.array2d[int], diagonal: wp.array2d[float],
        reference: wp.array2d[float], row_velocity: wp.array2d[float], nnz: wp.array[int],
    ):
        contact = wp.tid()
        if contact >= contact_count[0]:
            return

        if not (contact_type[contact] & ContactType.CONSTRAINT.value):
            constraint._clear_contact_efc_address(contact, 0, efc_address)
            return

        pair = geom[contact]
        first_body = body_weldid[geom_bodyid[pair[0]]]
        second_body = body_weldid[geom_bodyid[pair[1]]]
        first1 = body_dofadr[first_body] + body_dofnum[first_body] - 1
        first2 = body_dofadr[second_body] + body_dofnum[second_body] - 1
        layout = generated_layout(parent, first1, first2, dimension[contact], distance[contact], margin[contact], True)
        rows = layout[0]
        width = layout[1]
        if rows == 0:
            constraint._clear_contact_efc_address(contact, 0, efc_address)
            return
        constraint._clear_contact_efc_address(contact, rows, efc_address)

        world = world_of[contact]
        address = constraint._reserve_efc_nnz(nefc, row_capacity, nnz_capacity, world, rows, width, nnz)
        if address < 0:
            constraint._clear_contact_efc_address(contact, 0, efc_address)
            return
        base = wp.atomic_add(nefc, world, rows)
        if base + rows > row_capacity:
            constraint._reject_contact_efc(True, row_capacity, nnz_capacity, world, contact, base, rows,
                                           efc_address, row_type, row_id, row_width, row_address, diagonal, reference)
            return
        for dim in range(rows):
            row = base + dim
            efc_address[contact, dim] = row
            row_id[world, row] = contact
            row_velocity[world, row] = 0.0
            row_address[world, row] = address + dim * width
            row_width[world, row] = width
        group = wp.atomic_add(groups, world, 1)
        group_address[world, group] = base
        group_width[world, group] = rows

    return _contact_layout_generated


class ContactLayoutStage:
    def __init__(self, model, data, preamble, report):
        if (model.nv != 61 or model.opt.cone != ConeType.PYRAMIDAL or model.opt.solver != SolverType.NEWTON
                or not model.is_sparse or model.nflex or model.flg_adhesion):
            raise RuntimeError("Expected the sparse pyramidal SONIC 089 constraint allocator")
        launch = next(n for n in report["kernel_launches"] if n["kernel"].startswith("_efc_contact_init__"))
        if launch["blockX"] != BLOCK or (data.nworld == report["worlds"]
                                         and launch["gridX"] != (data.naconmax + BLOCK - 1) // BLOCK):
            raise RuntimeError("Unexpected Warp contact-initialization grid")
        self.capacity = data.naconmax
        self.parent = wp.array(model.dof_parentid.numpy().astype(np.int64), device=data.qvel.device)
        self.original = constraint._efc_contact_init(ConeType.PYRAMIDAL, True, True, False)
        self.generated = layout_kernel(preamble.read_text())
        wp.load_module(module=self.generated.module, device=data.qvel.device, block_dim=BLOCK)

    def arguments(self, kwargs):
        inputs = kwargs["inputs"]
        if kwargs["dim"] != self.capacity or kwargs.get("block_dim", BLOCK) != BLOCK:
            raise RuntimeError("Unexpected rigid contact initialization launch")
        # Replace the parent table's scalar representation and drop the adhesion field,
        # which the pinned non-adhesive specialization does not read.
        return dict(kwargs, inputs=[*inputs[:3], self.parent, *inputs[4:11], *inputs[12:]])

    @contextmanager
    def replace(self):
        original_launch = wp.launch

        def dispatch(kernel, *args, **kwargs):
            if kernel is self.original:
                return original_launch(self.generated, *args, **self.arguments(kwargs))
            return original_launch(kernel, *args, **kwargs)

        with patch.object(wp, "launch", dispatch):
            yield


def canonical(outputs, contact_count, world_of):
    indices = outputs[1].numpy()[:contact_count]
    valid = indices >= 0
    contact, dimension = np.nonzero(valid)
    world, row = world_of[contact], indices[valid]
    row_width = outputs[7].numpy()[world, row]
    row_address = outputs[8].numpy()[world, row]
    np.testing.assert_array_equal(outputs[3].numpy()[world, row], contact)
    np.testing.assert_array_equal(indices[contact, 0] + dimension, row)
    np.testing.assert_array_equal(outputs[8].numpy()[world, indices[contact, 0]] + dimension * row_width, row_address)
    np.testing.assert_array_equal(outputs[11].numpy()[world, row], 0)

    # Counters and per-contact metadata must match independent of atomic order.
    # Explicitly rule out rows or packed entries claimed by two contacts.
    np.testing.assert_equal(len(np.unique(np.stack((world, row), axis=1), axis=0)), len(row))
    nonempty = row_width > 0
    order = np.lexsort((row_address[nonempty], world[nonempty]))
    packed_start = row_address[nonempty][order]
    packed_end = packed_start + row_width[nonempty][order]
    packed_world = world[nonempty][order]
    if ((packed_world[1:] == packed_world[:-1]) & (packed_start[1:] < packed_end[:-1])).any():
        raise AssertionError("Sparse row storage overlaps across contacts")
    group_count = outputs[6].numpy()
    group_address = outputs[4].numpy()
    contact_heads = np.full(outputs[3].shape, -1, dtype=np.int32)
    active = np.flatnonzero(valid[:, 0])
    contact_heads[world_of[active], indices[active, 0]] = active
    mask = ((np.arange(group_address.shape[1])[None, :] < group_count[:, None])
            & (group_address >= 0) & (group_address < contact_heads.shape[1]))
    group_world = np.broadcast_to(np.arange(len(group_count))[:, None], mask.shape)[mask]
    group_row = group_address[mask]
    group_width = outputs[5].numpy()[mask]
    group_contact = contact_heads[group_world, group_row]
    belongs_to_contact = group_contact >= 0
    ordered = np.argsort(group_contact[belongs_to_contact])
    np.testing.assert_array_equal(group_contact[belongs_to_contact][ordered], active)
    np.testing.assert_array_equal(group_width[belongs_to_contact][ordered], np.count_nonzero(valid[active], axis=1))
    return valid, row_width


def compare(original, generated, contact_count, world_of):
    for i in (0, 6, 12):
        np.testing.assert_array_equal(original[i].numpy(), generated[i].numpy())
    expected, expected_width = canonical(original, contact_count, world_of)
    actual, actual_width = canonical(generated, contact_count, world_of)
    np.testing.assert_array_equal(actual, expected)
    np.testing.assert_array_equal(actual_width, expected_width)
    return int(np.count_nonzero(actual)), int(np.sum(actual_width))


def verify(preamble, report, model, worlds, deterministic):
    engine, data = gpu_data(model, start_state(model, "collision"), worlds)
    if deterministic:
        engine.opt.deterministic = DeterminismType.ALL
    stage = ContactLayoutStage(engine, data, preamble, report)
    original_launch = wp.launch
    total_rows, nnz, steps = 0, 0, 0
    rng = np.random.default_rng(157)

    def dispatch(kernel, *args, **kwargs):
        nonlocal total_rows, nnz, steps
        if kernel is not stage.original:
            return original_launch(kernel, *args, **kwargs)
        candidate = [wp.clone(output) for output in kwargs["outputs"]]
        original_launch(stage.generated, *args, **dict(stage.arguments(kwargs), outputs=candidate))
        result = original_launch(kernel, *args, **kwargs)
        count = int(data.nacon.numpy()[0])
        allocated, entries = compare(kwargs["outputs"], candidate, count, data.contact.worldid.numpy()[:count])
        total_rows += allocated
        nnz += entries
        steps += 1
        return result

    with patch.object(wp, "launch", dispatch):
        for step in range(STEPS):
            if step % 4 == 0:
                ctrl = rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)
                wp.copy(data.ctrl, wp.array(ctrl))
            mjw.step(engine, data)
    if steps != STEPS or not total_rows:
        raise RuntimeError("Expected the rigid allocator in every contact step")
    return dict(worlds=worlds, steps=steps, contact_rows=total_rows, jacobian_entries=nnz,
                threads=BLOCK, grid=(stage.capacity + BLOCK - 1) // BLOCK, deterministic=deterministic)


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
