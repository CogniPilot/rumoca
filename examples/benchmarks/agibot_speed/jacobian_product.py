"""Compare generated sparse Jacobian row products with Warp's Newton inputs."""

import argparse
from contextlib import contextmanager
import json
from pathlib import Path
from unittest.mock import patch

from mujoco_warp._src import solver
import numpy as np
import warp as wp

from cuda_replay import ClockSolver, export_cuda, slot_range
from reference import check_gpu_versions

FIXTURE = "Agibot089JacobianRow"
ROW_WIDTH = 61
MODES = ("Jaref_initial", "Jx_initial")


@wp.kernel(enable_backward=False)
def pack_jacobian(
    nefc: wp.array[int], addresses: wp.array2d[int], counts: wp.array2d[int],
    columns: wp.array3d[int], jacobian: wp.array3d[float], vector: wp.array2d[float],
    reference: wp.array2d[float], subtract: bool, skip: wp.array[bool],
    coefficient_offset: int, vector_offset: int, count_cell: int, reference_cell: int, subtract_cell: int,
    params: wp.array2d[wp.float64],
):
    lane, i = wp.tid()
    capacity = addresses.shape[1]
    world = lane // capacity
    row = lane % capacity
    active = row < nefc[world] and not skip[world]
    count = counts[world, row] if active else 0
    if i == 0:
        params[lane, count_cell] = wp.float64(count)
        params[lane, reference_cell] = wp.float64(reference[world, row]) if active else wp.float64(0.0)
        params[lane, subtract_cell] = wp.float64(1.0) if subtract else wp.float64(0.0)
    if i < count:
        index = addresses[world, row] + i
        params[lane, coefficient_offset + i] = wp.float64(jacobian[world, 0, index])
        params[lane, vector_offset + i] = wp.float64(vector[world, columns[world, 0, index]])


@wp.kernel(enable_backward=False)
def publish_jacobian(
    params: wp.array2d[wp.float64], status: wp.array[int], result_cell: int, capacity: int,
    nefc: wp.array[int], skip: wp.array[bool], result: wp.array2d[float],
):
    world, row = wp.tid()
    if row < nefc[world] and not skip[world]:
        lane = world * capacity + row
        result[world, row] = wp.float32(params[lane, result_cell]) if status[lane] >= 0 else wp.nan


class JacobianStage:
    def __init__(self, data, cubin, threads):
        description = json.loads(cubin.with_name("layout.json").read_text())
        self.layout = description["layout"]
        params = np.full((data.nworld * data.njmax, self.layout["p_scalars"]), np.nan, dtype=np.float64)
        self.clock = ClockSolver(cubin, FIXTURE, params, description, threads=threads)
        offsets = [
            slot_range(self.layout, name, "P", ROW_WIDTH).start for name in ("coefficient", "vectorValue")
        ]
        offsets.extend(self.layout["bindings"][name]["P"]["index"]
                       for name in ("entries", "reference", "subtractReference"))
        self.input_offsets = offsets
        self.output_offset = self.layout["bindings"]["product"]["P"]["index"]
        wp.load_module(device=self.clock.p.device)

    @contextmanager
    def replace(self, model, data):
        calls = 0
        params, status = self.clock.p, self.clock.status

        def dispatch(m, d, context, vector, output, skip, subtract_aref=False):
            nonlocal calls
            if m is not model or d is not data or not m.is_sparse or solver._sparse_compact(context):
                raise RuntimeError("Unexpected Jacobian product outside the SONIC 089 fixture")
            calls += 1
            wp.launch(
                pack_jacobian, dim=(params.shape[0], ROW_WIDTH),
                inputs=[d.nefc, d.efc.J_rowadr, d.efc.J_rownnz, d.efc.J_colind, d.efc.J, vector,
                        d.efc.aref, subtract_aref, skip, *self.input_offsets], outputs=[params],
            )
            self.clock.run()
            wp.launch(
                publish_jacobian, dim=(d.nworld, d.njmax),
                inputs=[params, status, self.output_offset, d.njmax, d.nefc, skip], outputs=[output],
            )

        with patch.object(solver, "_mul_jac_vec", dispatch):
            yield
        if not calls:
            raise RuntimeError("The captured graph did not use the generated Jacobian product")


def prepare(case, trace, layout, worlds, rows, mode):
    active = np.arange(rows)[None, :] < trace["nefc"][case, None]
    entries = np.where(active, trace["J_rownnz"][case], 0)
    if np.any(entries > ROW_WIDTH) or np.any(entries < 0):
        raise RuntimeError("Sparse row exceeds the available column count")
    offsets = trace["J_rowadr"][case, :, None] + np.arange(ROW_WIDTH)[None, None, :]
    valid = np.arange(ROW_WIDTH)[None, None, :] < entries[:, :, None]
    offsets = np.where(valid, offsets, 0)
    cohort = case[:, None, None]
    column = np.where(valid, trace["J_colind"][cohort, 0, offsets], 0)
    values = trace[mode + "_vector"]
    params = np.full((worlds * rows, layout["p_scalars"]), np.nan, dtype=np.float64)
    params[:, slot_range(layout, "coefficient", "P", ROW_WIDTH)] = trace["J"][cohort, 0, offsets].reshape(-1, ROW_WIDTH)
    params[:, slot_range(layout, "vectorValue", "P", ROW_WIDTH)] = values[cohort, column].reshape(-1, ROW_WIDTH)
    for name, value in {
        "entries": entries.reshape(-1),
        "reference": np.where(active, trace["aref"][case], 0).reshape(-1),
        "subtractReference": mode == "Jaref_initial",
    }.items():
        params[:, layout["bindings"][name]["P"]["index"]] = value
    return params, active


def replay(trace, description, cubin, report, launch, mode):
    worlds = report["worlds"]
    rows = int(trace["row_capacity"])
    layout = description["layout"]
    case = np.arange(worlds) % len(trace["nefc"])
    params, active = prepare(case, trace, layout, worlds, rows, mode)
    solver = ClockSolver(cubin, FIXTURE, params, description, threads=launch["blockX"])
    try:
        if solver.dimensions["gridX"] != launch["gridX"]:
            raise RuntimeError("Generated Jacobi product does not match Warp's full-row launch")
        solver.run()
        if (solver.status.numpy() < 0).any():
            raise RuntimeError("Generated Jacobi product failed")
        cell = layout["bindings"]["product"]["P"]["index"]
        values = solver.p[:, cell].numpy().astype(np.float32).reshape(worlds, rows)
        expected = trace[mode][case][active]
        np.testing.assert_array_equal(values[active].view(np.uint32), expected.view(np.uint32))
    finally:
        solver.close()
    return int(active.sum())


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("deployment", type=Path)
    parser.add_argument("trace", type=Path, nargs="+")
    parser.add_argument("--nvcc", default="nvcc")
    args = parser.parse_args()
    check_gpu_versions()
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    args.output = args.output.resolve()
    report = json.loads(args.deployment.read_text())
    args.sm = report["fixture"]["cuda_sm"]
    launch = next(node for node in report["kernel_launches"] if node["kernel"].startswith("_mul_jac_vec_kernel_"))
    args.output.mkdir()
    cubin = export_cuda(
        args, Path(__file__).with_name(FIXTURE + ".mo"), "agibot-089-jacobian-row",
        {"layout.json": Path(__file__).with_name("layout.json.jinja").read_text()},
    )
    description = json.loads(cubin.with_name("layout.json").read_text())
    with wp.ScopedDevice("cuda:0"):
        for path in args.trace:
            with np.load(path) as archive:
                trace = dict(archive)
            for mode in MODES:
                compared = replay(trace, description, cubin, report, launch, mode)
                print(json.dumps({
                    "trace": str(path), "mode": mode, "worlds": report["worlds"],
                    "grid_blocks": launch["gridX"], "block_threads": launch["blockX"],
                    "bit_exact_scalars": compared,
                }), flush=True)


if __name__ == "__main__":
    main()
