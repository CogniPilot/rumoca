"""Compile and replay the Modelica inertial-frame Map against MuJoCo Warp."""

import argparse
from contextlib import contextmanager
import ctypes as ct
import hashlib
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import smooth
from mujoco_warp._src.types import DeterminismType
import numpy as np
import warp as wp

from cuda_replay import Kernel, export_cuda
from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

FIXTURE = "Agibot089InertialFrames"


def export(args, block_threads):
    cubin = export_cuda(
        args, Path(__file__).with_name(FIXTURE + ".mo"), "agibot-089-inertial-frames",
        {"dispatch.json": '{% include "cuda-map-dispatch.json.jinja" %}\n'},
        f"""

[cuda_maps]
block_threads = {block_threads}
points_per_thread = 1
occupancy_waves = 0
""",
    )
    dispatch = json.loads(cubin.with_name("dispatch.json").read_text())
    return cubin, dispatch["maps"]


def launch_map(kernel, launch, arrays, worlds):
    arguments = [ct.c_uint64(array.ptr) for array in arrays] + [ct.c_uint(worlds)]
    kernel.launch(launch, arguments)


def map_buffers(stage, model, data, launch):
    worlds, bodies = data.nworld, model.nbody
    if stage["stage"]["points"] != bodies or stage["threads"] != bodies:
        raise RuntimeError("Expected one generated worker per body")
    threads = stage["block_threads"]
    if (
        threads != launch["blockX"]
        or launch["gridX"] != (worlds * bodies + threads - 1) // threads
        or any(launch[f"{dim}{axis}"] != 1 for dim in ("grid", "block") for axis in "YZ")
    ):
        raise RuntimeError("Generated Map does not match the recorded Warp launch geometry")
    if stage["stage"]["result"]["scalar"]["profile"]["format"] != "binary32":
        raise RuntimeError("Expected Binary32 Map outputs")
    local_center = wp.array(np.tile(model.body_ipos.numpy(), (worlds, 1, 1)), dtype=wp.float32)
    local_orientation = wp.array(np.tile(model.body_iquat.numpy(), (worlds, 1, 1)), dtype=wp.float32)
    inputs = wp.array([data.xpos.ptr, data.xquat.ptr, local_center.ptr, local_orientation.ptr], dtype=wp.uint64)
    result = wp.empty((worlds, bodies, 7), dtype=wp.float32)
    workspace = wp.empty(
        launch["gridX"] * launch["blockX"] * max(1, stage["workspace_bytes"]), dtype=wp.uint8,
    )
    status = wp.empty((worlds, bodies), dtype=wp.int32)
    return (inputs, result, workspace, status), (local_center, local_orientation)


@contextmanager
def replace_inertial_frames(data, kernel, launch, arrays):
    result = arrays[1]
    fields = {
        "shape": result.shape[:2], "strides": result.strides[:2], "device": result.device,
    }
    data.xipos = wp.array(ptr=result.ptr, dtype=wp.vec3, **fields)
    data.xiquat = wp.array(ptr=result.ptr + 3 * result.strides[2], dtype=wp.quat, **fields)
    original = wp.launch
    replacements = 0

    def dispatch(operation, *args, **kwargs):
        nonlocal replacements
        if operation is smooth._compute_body_inertial_frames:
            replacements += 1
            launch_map(kernel, launch, arrays, data.nworld)
            return None
        return original(operation, *args, **kwargs)

    with patch.object(wp, "launch", dispatch):
        yield
    if replacements != 1:
        raise RuntimeError(f"Expected to replace one inertial-frame kernel, replaced {replacements}")


def check_rollout(model, initial, worlds, cubin, map_entry, launch):
    gpu_model, reference = gpu_data(model, initial, worlds)
    _, candidate = gpu_data(model, initial, worlds)
    gpu_model.opt.deterministic = DeterminismType.ALL
    threads = launch["blockX"]
    launch = dict(launch, gridX=(worlds * model.nbody + threads - 1) // threads)
    arrays, _local_inputs = map_buffers(map_entry, gpu_model, candidate, launch)
    kernel = Kernel(cubin, f'{FIXTURE}_map_{map_entry["family"]}_batch')
    compared = 0
    try:
        with wp.ScopedCapture() as expected:
            mjw.step(gpu_model, reference)
        with wp.ScopedCapture() as actual, replace_inertial_frames(candidate, kernel, launch, arrays):
            mjw.step(gpu_model, candidate)
        for step in range(1, STEPS + 1):
            wp.capture_launch(expected.graph)
            wp.capture_launch(actual.graph)
            for field in ("xipos", "xiquat", "qpos", "qvel", "qacc", "qacc_warmstart", "time"):
                left = getattr(reference, field).numpy()
                right = getattr(candidate, field).numpy()
                if not np.isfinite(right).all() or not np.array_equal(left.view(np.uint32), right.view(np.uint32)):
                    raise RuntimeError(f"{field} differs at step {step}, max error {np.max(np.abs(left - right))}")
                compared += right.size
            if arrays[3].numpy().any():
                raise RuntimeError(f"Generated Map failed at step {step}")
        del actual
    finally:
        wp.synchronize()
        kernel.close()
    return compared


def replay(args, report, cubin, map_entry, launch):
    model = load(args.xml)
    initial = start_state(model, report["scene"])
    with wp.ScopedDevice("cuda:0"):
        gpu_model, data = gpu_data(model, initial, report["worlds"])
        arrays, _local_inputs = map_buffers(map_entry, gpu_model, data, launch)
        kernel = Kernel(cubin, f'{FIXTURE}_map_{map_entry["family"]}_batch')
        mismatches = 0
        max_abs = 0.0
        try:
            resources = kernel.resources()
            for _ in range(STEPS):
                mjw.step(gpu_model, data)
                smooth.kinematics(gpu_model, data)
                launch_map(kernel, launch, arrays, data.nworld)
                actual = arrays[1].numpy()
                expected = np.concatenate((data.xipos.numpy(), data.xiquat.numpy()), axis=-1)
                if arrays[3].numpy().any() or not np.isfinite(actual).all():
                    raise RuntimeError("Generated Map produced invalid output")
                mismatches += int(np.count_nonzero(actual.view(np.uint32) != expected.view(np.uint32)))
                max_abs = max(max_abs, float(np.max(np.abs(actual - expected))))
        finally:
            wp.synchronize()
            kernel.close()
        rollout_scalars = 0
        # Warp's deterministic sort/reduce scratch exceeds its signed array
        # extent at the full benchmark batch. Stage comparisons run at full size.
        rollout_worlds = min(16, data.nworld)
        if mismatches == 0:
            rollout_scalars = check_rollout(model, initial, rollout_worlds, cubin, map_entry, launch)
    print(json.dumps({
        "worlds": report["worlds"], "steps": STEPS,
        "scalars_compared": STEPS * report["worlds"] * model.nbody * 7,
        "bit_mismatches": mismatches, "max_absolute_error": max_abs,
        "bit_exact_rollout_scalars": rollout_scalars,
        "rollout_worlds": rollout_worlds,
        "block_threads": launch["blockX"], "grid_blocks": launch["gridX"],
        "rumoca": resources,
        "warp": {
            "static_shared_bytes": launch["staticSharedMemory"],
            "local_bytes_per_thread": launch["localMemoryPerThread"],
            "registers_per_thread": launch["registersPerThread"],
        },
    }))
    if mismatches:
        raise SystemExit("Inertial frames differ from MuJoCo Warp")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("xml", type=Path)
    parser.add_argument("deployment", type=Path)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--nvcc", default="nvcc")
    args = parser.parse_args()
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    args.output = args.output.resolve()
    check_gpu_versions()
    report = json.loads(args.deployment.read_text())
    if report["model_sha256"] != hashlib.sha256(args.xml.read_bytes()).hexdigest():
        raise RuntimeError("XML does not match the profiled Warp deployment")
    args.xml = args.xml.resolve()
    args.sm = report["fixture"]["cuda_sm"]
    launch = next(node for node in report["kernel_launches"]
                  if node["kernel"].startswith("_compute_body_inertial_frames_"))
    args.output.mkdir()
    cubin, entries = export(args, launch["blockX"])
    entry, = [item for item in entries if item["stage"]["points"] == report["fixture"]["bodies"]]
    replay(args, report, cubin, entry, launch)


if __name__ == "__main__":
    main()
