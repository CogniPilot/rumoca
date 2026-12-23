"""Replay SONIC 089 branch kinematics directly on Warp's resident frame buffers."""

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
from warp._src import build, context

from cuda_replay import Kernel, emit_resident_operators, resident_launch_geometry
from kinematic_branches import BRANCHES, JOINTS, POSITIONS, branches
from reference import STEPS, check_gpu_versions, gpu_data, load, self_contact_state, start_state


SOURCE = Path(__file__).resolve().parent
FIXTURE = "Agibot089ResidentKinematics"
WORLD_BODIES = 47
THREADS = 256
INPUTS = (0, 1, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13)


def export(args, report):
    vec, quat = ("real", [3]), ("real", [4])
    signatures = (
        ("BODY", [vec, quat, vec, quat, vec, vec, ("real", [7]), ("real", []), ("integer", [])], [13]),
    )
    destination, operators = emit_resident_operators(
        args, SOURCE / (FIXTURE + ".mo"), "agibot-089-resident-kinematics", "RMC_BRANCH",
        signatures, predicate_owners=("BODY",),
    )
    schedule = SOURCE / "kinematic_branches_warp.cu"
    source = destination / schedule.name
    source.write_text(operators + "\n" + schedule.read_text())
    cubin = source.with_suffix(".cubin")
    build.build_cuda(str(source), report["fixture"]["cuda_sm"], str(cubin),
                     pch_dir=context.runtime.get_nvrtc_pch_dir(), fuse_fp=False)
    return cubin


class ResidentBranchStage:
    def __init__(self, model, engine, data, cubin, report):
        if (model.nbody, model.njnt, model.nq) != (WORLD_BODIES, JOINTS, POSITIONS):
            raise RuntimeError("Expected the SONIC 089 resident body and joint layout")
        branches(engine, model)
        shared_tables = (engine.body_pos, engine.body_quat, engine.jnt_pos, engine.jnt_axis, engine.qpos0)
        if any(table.shape[0] != 1 for table in shared_tables):
            raise RuntimeError("Expected the shared SONIC 089 model tables")
        self.worlds = data.nworld
        self.geometry = resident_launch_geometry(report, self.worlds, "_kinematics_branch", (BRANCHES,), THREADS)
        self.kernel = Kernel(cubin, FIXTURE)

    def launch(self, kwargs, outputs):
        if kwargs["dim"] != (self.worlds, BRANCHES) or kwargs.get("block_dim", THREADS) != THREADS:
            raise RuntimeError("Unexpected Warp branch launch")
        inputs = kwargs["inputs"]
        buffers = [*(inputs[i] for i in INPUTS), *outputs]
        if len(inputs) != 16 or len(outputs) != 4 or any(not array.is_contiguous for array in buffers):
            raise RuntimeError("Expected the contiguous Warp branch buffers")
        arguments = [ct.c_uint64(array.ptr) for array in buffers] + [ct.c_uint(self.worlds)]
        self.kernel.launch(self.geometry, arguments)

    @contextmanager
    def replace(self):
        original = wp.launch
        calls = 0

        def dispatch(operation, *args, **kwargs):
            nonlocal calls
            if operation is smooth._kinematics_branch:
                self.launch(kwargs, kwargs["outputs"])
                calls += 1
                return None
            return original(operation, *args, **kwargs)

        with patch.object(wp, "launch", dispatch):
            yield
        if calls != 1:
            raise RuntimeError(f"Expected one Warp branch launch, found {calls}")

    def close(self):
        wp.synchronize()
        self.kernel.close()


def verify(args, report, model, cubin):
    scene = report["scene"]
    initial = self_contact_state(model) if args.self_contact else start_state(model, scene)
    worlds = report["worlds"] if args.worlds is None else args.worlds
    engine, data = gpu_data(model, initial, worlds)
    if args.deterministic:
        engine.opt.deterministic = DeterminismType.ALL
    stage = ResidentBranchStage(model, engine, data, cubin, report)
    fields = ("xpos", "xquat", "xanchor", "xaxis")
    scratch = [wp.empty_like(getattr(data, name)) for name in fields]
    stock_launch = wp.launch
    compared = 0
    calls = 0

    def dispatch(operation, *parameters, **kwargs):
        nonlocal compared, calls
        if operation is not smooth._kinematics_branch:
            return stock_launch(operation, *parameters, **kwargs)
        original = kwargs["outputs"]
        for candidate in scratch:
            candidate.fill_(candidate.dtype(np.nan))
        # The branch launch reads the world frame, which is initialized outside the kernel.
        for candidate, stock in zip(scratch[:2], original[:2]):
            wp.copy(candidate[:, :1], stock[:, :1])
        stage.launch(kwargs, scratch)
        result = stock_launch(operation, *parameters, **kwargs)
        for label, candidate, stock in zip(fields, scratch, original):
            actual, expected = candidate.numpy(), stock.numpy()
            np.testing.assert_array_equal(actual.view(np.uint32), expected.view(np.uint32),
                                          err_msg=f"{label} after branch launch {calls + 1}")
            compared += actual.size
        calls += 1
        return result

    try:
        rng = np.random.default_rng(157)
        with patch.object(wp, "launch", dispatch):
            for step in range(STEPS):
                if step % 4 == 0:
                    wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
                mjw.step(engine, data)
        if calls != STEPS:
            raise RuntimeError("Expected one branch launch per physics step")
        reference = {name: resources for module in report["warp_modules"]
                     for name, resources in module["driver_resources"].items()
                     if name.startswith("_kinematics_branch_")}
        print(json.dumps(dict(worlds=worlds, steps=calls, bit_exact_values=compared, geometry=stage.geometry,
                              resources=dict(reference=reference, candidate=stage.kernel.resources()))), flush=True)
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
    parser.add_argument("--self-contact", action="store_true")
    args = parser.parse_args()
    args.compiler, args.msl, args.xml = (path.resolve() for path in (args.compiler, args.msl, args.xml))
    args.cubin = None if args.cubin is None else args.cubin.resolve()
    check_gpu_versions()
    report = json.loads(args.deployment.read_text())
    if hashlib.sha256(args.xml.read_bytes()).hexdigest() != report["model_sha256"]:
        parser.error("XML does not match the profiled Warp deployment")
    if args.worlds is not None and args.worlds < 1:
        parser.error("--worlds must be positive")
    if args.self_contact and report["scene"] != "collision":
        parser.error("--self-contact requires a collision capture")
    with wp.ScopedDevice("cuda:0"):
        cubin = args.cubin if args.cubin is not None else export(args, report)
        verify(args, report, load(args.xml), cubin)


if __name__ == "__main__":
    main()
