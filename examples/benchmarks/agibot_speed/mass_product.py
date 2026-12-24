"""Verify one generated CUDA thread per DOF of Warp's sparse inertia product."""

import argparse
from contextlib import contextmanager
import json
from pathlib import Path
from unittest.mock import patch

from mujoco_warp._src import support
import numpy as np
import warp as wp

from cuda_replay import ClockSolver, export_cuda, slot_range
from reference import check_gpu_versions

FIXTURE = "Agibot089MassProductRow"
DOFS = 61


@wp.kernel(enable_backward=False)
def pack_product(
    mass: wp.array2d[float], vector: wp.array2d[float], mass_offset: int, vector_offset: int,
    p: wp.array2d[wp.float64],
):
    lane, i = wp.tid()
    world = lane // DOFS
    if i < mass.shape[1]:
        p[lane, mass_offset + i] = wp.float64(mass[world, i])
    else:
        j = i - mass.shape[1]
        p[lane, vector_offset + j] = wp.float64(vector[world, j])


@wp.kernel(enable_backward=False)
def publish_product(
    p: wp.array2d[wp.float64], status: wp.array[int], product: int, skip: wp.array[bool],
    output: wp.array2d[float],
):
    world, row = wp.tid()
    if not skip[world]:
        lane = world * DOFS + row
        output[world, row] = wp.float32(p[lane, product]) if status[lane] >= 0 else wp.nan


def static_inputs(layout, worlds, rowadr, gather):
    inputs = np.full((worlds * DOFS, layout["p_scalars"]), np.nan, dtype=np.float64)
    for name, values in (("rowOffset", rowadr), ("gather", gather)):
        inputs[:, slot_range(layout, name, "P", len(values))] = values
    inputs[:, layout["bindings"]["row"]["P"]["index"]] = np.tile(np.arange(1, DOFS + 1), worlds)
    return inputs


class MassProductStage:
    def __init__(self, model, data, cubin, threads):
        description = json.loads(cubin.with_name("layout.json").read_text())
        self.layout = description["layout"]
        inputs = static_inputs(
            self.layout, data.nworld, model.M_mulm_rowadr.numpy(), model.M_mulm_entry.numpy(),
        )
        self.clock = ClockSolver(cubin, FIXTURE, inputs, description, threads=threads)
        self.run_all = wp.zeros(data.nworld, dtype=wp.bool)

    @contextmanager
    def replace(self, model, data):
        mass_offset = slot_range(self.layout, "mass", "P", 654).start
        vector_offset = slot_range(self.layout, "vector", "P", DOFS).start
        product_offset = self.layout["bindings"]["product"]["P"]["index"]
        p, status = self.clock.p, self.clock.status
        calls = 0

        def dispatch(m, d, result, vector, skip=None, M=None):
            nonlocal calls
            mass = d.M if M is None else M
            if m is not model or d is not data or mass.shape != (data.nworld, 654):
                raise RuntimeError("Unexpected mass product outside the SONIC 089 fixture")
            calls += 1
            wp.launch(
                pack_product, dim=(p.shape[0], mass.shape[1] + DOFS),
                inputs=[mass, vector, mass_offset, vector_offset], outputs=[p],
            )
            self.clock.run()
            wp.launch(
                publish_product, dim=(data.nworld, DOFS),
                inputs=[p, status, product_offset, self.run_all if skip is None else skip],
                outputs=[result],
            )

        with patch.object(support, "mul_m", dispatch):
            yield
        if not calls:
            raise RuntimeError("The captured graph did not use the generated mass product")


def prepare(trace, layout, worlds):
    cases = np.arange(worlds) % len(trace["M"])
    inputs = static_inputs(layout, worlds, trace["mass_product_rowadr"], trace["mass_product_gather"])
    for name, values in {
        "mass": trace["M"][cases],
        "vector": trace["Ma_initial_vector"][cases],
    }.items():
        inputs[:, slot_range(layout, name, "P", values.shape[1])] = np.repeat(values, DOFS, axis=0)
    return inputs, trace["Ma_initial"][cases]


def replay(cubin, trace, description, worlds, launch):
    layout = description["layout"]
    inputs, expected = prepare(trace, layout, worlds)
    solver = ClockSolver(cubin, FIXTURE, inputs, description, threads=launch["blockX"])
    try:
        if solver.dimensions["gridX"] != launch["gridX"]:
            raise RuntimeError("Generated mass product launch does not match Warp")
        solver.run()
        if (solver.status.numpy() < 0).any():
            raise RuntimeError("Generated mass product failed")
        cell = layout["bindings"]["product"]["P"]["index"]
        actual = solver.p[:, cell].numpy().astype(np.float32).reshape(expected.shape)
    finally:
        solver.close()
    np.testing.assert_array_equal(actual.view(np.uint32), expected.view(np.uint32))
    return int(actual.size)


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
    launch = next(node for node in report["kernel_launches"] if node["kernel"].startswith("mul_m_kernel_"))
    args.output.mkdir()
    cubin = export_cuda(
        args, Path(__file__).with_name(FIXTURE + ".mo"), "agibot-089-mass-product-row",
        {"layout.json": Path(__file__).with_name("layout.json.jinja").read_text()},
    )
    description = json.loads(cubin.with_name("layout.json").read_text())
    with wp.ScopedDevice("cuda:0"):
        for path in args.trace:
            with np.load(path) as archive:
                trace = dict(archive)
            compared = replay(cubin, trace, description, report["worlds"], launch)
            print(json.dumps({
                "trace": str(path), "worlds": report["worlds"], "grid_blocks": launch["gridX"],
                "block_threads": launch["blockX"], "bit_exact_scalars": compared,
            }), flush=True)


if __name__ == "__main__":
    main()
