"""Compare the live SONIC 089 broadphase queues and their native CUDA launches."""

import argparse
from contextlib import contextmanager
import ctypes as ct
import hashlib
import json
from math import ceil
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import collision_driver
from mujoco_warp._src.types import BroadphaseFilter, BroadphaseType, DeterminismType, EnableBit
import numpy as np
import warp as wp

from cuda_replay import Kernel, dimensions, export_resident_operators
from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

SOURCE = Path(__file__).resolve().parent
THREADS = 128
SM = 86
GEOMETRIES = 66
PAIRS = 1799
FILTER = BroadphaseFilter.PLANE | BroadphaseFilter.SPHERE | BroadphaseFilter.OBB


def export(args):
    real = ("real", [])
    vec = ("real", [3])
    quat = ("real", [4])
    signatures = (
        ("PLANE", [real] * 5 + [vec, vec, quat], []),
        ("SPHERE", [real] * 6 + [vec, vec], []),
        ("BOX", [vec, vec, vec, quat] * 2 + [real] * 4, []),
    )
    return export_resident_operators(
        args, SOURCE / "Agibot089Broadphase.mo", "agibot-089-broadphase",
        SOURCE / "broadphase_warp.cu", "RMC_BROAD", signatures, SM, result_kind="boolean",
    )


def reference_kernel(model):
    tables = (model.geom_aabb, model.geom_rbound, model.geom_margin, model.geom_gap,
              model.pair_margin, model.pair_gap, model.geom_dataid)
    if (model.opt.enableflags & EnableBit.SLEEP or model.opt.broadphase != BroadphaseType.NXN
            or model.opt.broadphase_filter != FILTER or model.block_dim.nxn_broadphase != THREADS):
        raise RuntimeError("Expected the pinned awake NXN broadphase and its three filters")
    if model.ngeom != GEOMETRIES or model.nxn_geom_pair_filtered.shape != (PAIRS,):
        raise RuntimeError("Expected the SONIC 089 candidate table")
    if any(array.shape[0] != 1 for array in tables) or np.any(model.nxn_pairid_filtered.numpy() != -1):
        raise RuntimeError("Expected shared geometry properties and no explicit collision pairs")
    return collision_driver._nxn_broadphase(
        model.opt.broadphase_filter, *(array.shape[0] for array in tables), False, False, False,
    )


class BroadphaseStage:
    def __init__(self, model, data, cubin, report):
        self.original = reference_kernel(model)
        self.worlds = data.nworld
        self.capacity = data.naconmax
        if not 0 < self.worlds * PAIRS < 2**31 or self.worlds * GEOMETRIES * 4 >= 2**32:
            raise RuntimeError("Unsupported SONIC 089 broadphase batch size")
        reference, = [node for node in report["kernel_launches"] if node["kernel"].startswith("_nxn_broadphase__")]
        block_size, min_grid = wp.get_suggested_block_size(self.original, data.geom_xpos.device)
        self.max_blocks = 8 * block_size * min_grid // THREADS
        baseline = self.geometry(report["worlds"])
        if reference["dynamicSharedMemory"] or any(reference[key] != value for key, value in baseline.items()):
            raise RuntimeError("Unexpected Warp broadphase grid or block layout")
        self.launch_geometry = self.geometry(self.worlds)
        self.kernel = Kernel(cubin, "Agibot089Broadphase")

    def geometry(self, worlds):
        return dimensions(min(ceil(worlds * PAIRS / THREADS), self.max_blocks), THREADS)

    def launch(self, kwargs, outputs, capacity):
        if (kwargs["dim"] != (self.worlds, PAIRS) or kwargs["block_dim"] != THREADS
                or kwargs["max_blocks"] != self.max_blocks or kwargs["inputs"][14] != self.capacity):
            raise RuntimeError("Unexpected Warp NXN launch")
        inputs = kwargs["inputs"]
        arrays = [*(inputs[index] for index in (0, 3, 4, 5, 6, 9, 10, 11, 12)), *outputs]
        if any(not array.is_contiguous for array in arrays):
            raise RuntimeError("Expected contiguous collision buffers")
        arguments = [ct.c_uint64(array.ptr) for array in arrays]
        arguments += [ct.c_int(capacity), ct.c_uint(self.worlds)]
        self.kernel.launch(self.launch_geometry, arguments)

    @contextmanager
    def replace(self):
        original_launch = wp.launch
        calls = 0

        def dispatch(kernel, *args, **kwargs):
            nonlocal calls
            if kernel is not self.original:
                return original_launch(kernel, *args, **kwargs)
            self.launch(kwargs, kwargs["outputs"], self.capacity)
            calls += 1

        with patch.object(wp, "launch", dispatch):
            yield
        if calls != 1:
            raise RuntimeError("Expected one broadphase launch per captured physics step")

    def close(self):
        wp.synchronize()
        self.kernel.close()


def queue_records(outputs, entries):
    _, pairs, pair_ids, worlds = outputs
    table = np.column_stack((worlds.numpy()[:entries], pairs.numpy()[:entries], pair_ids.numpy()[:entries]))
    return table[np.lexsort(table.T[::-1])]


def validate_capacity(stage, kwargs, full_queue, count):
    """Exercise clipping and verify the queue never writes beyond its declared capacity."""
    limit = min(32, count - 1)
    if limit <= 0:
        raise RuntimeError("The collision scene must exercise broadphase overflow when capacity is reduced")
    outputs = [wp.full(1, 0, dtype=int), wp.full(limit + 1, wp.vec2i(-9, -9), dtype=wp.vec2i),
               wp.full(limit + 1, wp.vec2i(-9, -9), dtype=wp.vec2i), wp.full(limit + 1, -9, dtype=int)]
    stage.launch(kwargs, outputs, limit)
    np.testing.assert_array_equal(outputs[0].numpy(), [count])
    tail = [array.numpy()[-1] for array in outputs[1:]]
    if any(np.any(value != -9) for value in tail):
        raise RuntimeError("The native broadphase wrote past the supported queue capacity")
    subset = [tuple(row) for row in queue_records(outputs, limit)]
    if len(set(subset)) != limit or not set(subset).issubset(set(map(tuple, full_queue))):
        raise RuntimeError("The clipped native queue contains invalid or duplicated pairs")
    return limit


def verify(cubin, report, model, worlds, deterministic):
    engine, data = gpu_data(model, start_state(model, "collision"), worlds)
    if deterministic:
        engine.opt.deterministic = DeterminismType.ALL
    stage = BroadphaseStage(engine, data, cubin, report)
    count = wp.zeros(1, dtype=int)
    candidate = (count, wp.empty(stage.capacity, dtype=wp.vec2i), wp.empty(stage.capacity, dtype=wp.vec2i),
                 wp.empty(stage.capacity, dtype=int))
    original_launch = wp.launch
    compared = 0
    launches = 0
    clipped = 0
    rng = np.random.default_rng(157)

    def dispatch(kernel, *args, **kwargs):
        nonlocal compared, launches, clipped
        if kernel is not stage.original:
            return original_launch(kernel, *args, **kwargs)
        count.zero_()
        stage.launch(kwargs, candidate, stage.capacity)
        result = original_launch(kernel, *args, **kwargs)
        expected = kwargs["outputs"]
        entries = int(expected[0].numpy()[0])
        np.testing.assert_array_equal(count.numpy(), [entries])
        if entries > stage.capacity:
            raise RuntimeError("The reference overflowed the broadphase queue on the parity workload")
        full_queue = queue_records(expected, entries)
        np.testing.assert_array_equal(queue_records(candidate, entries), full_queue,
                                      err_msg=f"Broadphase candidate records at launch {launches}")
        if launches == 0:
            clipped = validate_capacity(stage, kwargs, full_queue, entries)
        compared += entries
        launches += 1
        return result

    try:
        with patch.object(wp, "launch", dispatch):
            for step in range(STEPS):
                if step % 4 == 0:
                    wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
                mjw.step(engine, data)
        if launches != STEPS:
            raise RuntimeError("Expected one broadphase launch on each physics step")
        return dict(worlds=worlds, deterministic=deterministic, steps=STEPS, launches=launches,
                    pair_tests=worlds * PAIRS * launches, matching_queue_records=compared, clipped_capacity=clipped,
                    geometry=stage.launch_geometry, resources=stage.kernel.resources())
    finally:
        stage.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("deployment", type=Path)
    parser.add_argument("xml", type=Path)
    parser.add_argument("--cubin", type=Path)
    parser.add_argument("--worlds", type=int)
    parser.add_argument("--deterministic", action="store_true")
    args = parser.parse_args()
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    check_gpu_versions()
    report = json.loads(args.deployment.read_text())
    worlds = report["worlds"] if args.worlds is None else args.worlds
    if (worlds < 1 or report["fixture"]["cuda_sm"] != SM or report["scene"] != "collision"
            or hashlib.sha256(args.xml.read_bytes()).hexdigest() != report["model_sha256"]):
        parser.error("Expected the pinned SONIC 089 collision deployment on sm86")
    with wp.ScopedDevice("cuda:0"):
        cubin = args.cubin.resolve() if args.cubin else export(args)
        print(json.dumps(verify(cubin, report, load(args.xml.resolve()), worlds, args.deterministic)), flush=True)


if __name__ == "__main__":
    main()
