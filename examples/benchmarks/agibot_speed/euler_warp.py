"""Bind the Modelica Euler updates to the pinned Warp GPU launch boundaries."""

import argparse
from contextlib import contextmanager
import ctypes as ct
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import forward
from mujoco_warp._src.types import EnableBit, MJ_MAXVAL, OverflowType
import numpy as np
import warp as wp
from warp._src import build, context

from cuda_replay import Kernel, dimensions, emit_resident_operators
from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

SOURCE = Path(__file__).resolve().parent
FIXTURE = "Agibot089EulerKinematics"
WIDTHS = (61, 44, 1, 61, 61)
NAMES = ("Velocity", "Position", "Time", "DampingDerivative", "DampingDiagonal")
PREFIXES = ("_next_velocity_", "_next_position_", "_next_time_", "_compute_damping_deriv_", "_euler_damp_qfrc_")


def export(args):
    real = ("real", [])
    signatures = (
        ("VELOCITY", [real] * 4, []),
        ("POSITION", [("real", [7]), ("real", [6]), real, real, ("integer", [])], [7]),
        ("TIME", [real] * 2, []),
        ("DAMPING_DERIVATIVE", [real, ("real", [2]), real], []),
        ("DAMPING_DIAGONAL", [("real", [3])], []),
    )
    generated, operators = emit_resident_operators(
        args, SOURCE / (FIXTURE + ".mo"), "agibot-089-euler-kinematics", "RMC_EULER", signatures,
        scalar_binary_operators={"TIME": "add"},
    )
    (generated / "euler.json").write_text(json.dumps({"workspace_bytes": 0}))
    cxx = generated / "euler_warp.cu"
    cxx.write_text(
        operators + "\n"
        + f"#define RMC_BADQACC_LIMIT {float(MJ_MAXVAL)}f\n#define RMC_BADQACC_FLAG {int(OverflowType.BADQACC)}\n"
        + (SOURCE / "euler_warp.cu").read_text(),
    )
    cubin = cxx.with_suffix(".cubin")
    build.build_cuda(str(cxx), 86, str(cubin), pch_dir=context.runtime.get_nvrtc_pch_dir(), fuse_fp=False)
    return cubin


def launches(report, worlds):
    result = []
    for prefix, name, width in zip(PREFIXES, NAMES, WIDTHS, strict=True):
        reference, = [node for node in report["kernel_launches"] if node["kernel"].startswith(prefix)]
        threads = reference["blockX"]
        if threads != 256 or reference["gridX"] != (report["worlds"] * width + threads - 1) // threads:
            raise RuntimeError(f"Unexpected Warp {name} deployment")
        result.append(dimensions((worlds * width + threads - 1) // threads, threads))
    return result


class EulerStage:
    def __init__(self, model, data, cubin, report):
        if (model.nv, model.njnt, model.nq) != (61, 44, 68) or model.opt.enableflags & EnableBit.SLEEP:
            raise RuntimeError("Expected the awake SONIC 089 Euler fixture")
        if data.M.shape[1] != 654 or (model.jnt_actuatorid.numpy() != -1).any():
            raise RuntimeError("Expected the SONIC 089 packed inertia with joint damping only")
        self.status = wp.zeros(data.nworld, dtype=wp.int32)
        stride = json.loads(cubin.with_name("euler.json").read_text())["workspace_bytes"]
        self.workspace = wp.empty(data.nworld * max(WIDTHS) * stride, dtype=wp.uint8) if stride else None
        self.launches = launches(report, data.nworld)
        self.kernel = Kernel(cubin, "Agibot089EulerVelocity")
        self.functions = tuple(self.kernel.entry("Agibot089Euler" + name) for name in NAMES)
        self.warn = bool(int(model.opt.warn_overflow) & OverflowType.BADQACC)
        blocks = (forward._next_velocity(False, True, self.warn, True), forward._next_position(False),
                  forward._next_time, forward._compute_damping_deriv(False), forward._euler_damp_qfrc(False))
        self.routes = {func: i for i, func in enumerate(blocks)}

    def launch(self, mode, inputs, outputs, worlds):
        step = inputs[0]
        args = [] if mode == 3 else [ct.c_uint64(step.ptr), ct.c_uint(step.shape[0])]
        if mode == 0:
            args += [ct.c_uint64(inputs[i].ptr) for i in (2, 3, 5)]
            args += [ct.c_float(inputs[6]), ct.c_bool(self.warn)]
        elif mode == 1:
            args += [ct.c_uint64(inputs[i].ptr) for i in (2, 3, 4, 6, 7)]
            args += [ct.c_float(inputs[9])]
        elif mode == 2:
            args += [ct.c_uint64(inputs[1].ptr)]
        elif mode == 3:
            linear, polynomial, velocity = inputs[3], inputs[4], inputs[10]
            args += [ct.c_uint64(linear.ptr), ct.c_uint(linear.shape[0]), ct.c_uint64(polynomial.ptr),
                     ct.c_uint(polynomial.shape[0]), ct.c_uint64(velocity.ptr)]
        else:
            args += [ct.c_uint64(inputs[i].ptr) for i in (2, 3, 5)]
        args += [ct.c_uint64(out.ptr) for out in outputs]
        workspace_ptr = self.workspace.ptr if self.workspace is not None else 0
        args += [ct.c_uint64(self.status.ptr), ct.c_uint64(workspace_ptr), ct.c_uint(worlds)]
        self.kernel.launch(self.launches[mode], args, function=self.functions[mode])

    @contextmanager
    def replace(self, data):
        original = wp.launch
        calls = []

        def dispatch(kernel, *args, **kwargs):
            mode = self.routes.get(kernel)
            if mode is None:
                return original(kernel, *args, **kwargs)
            self.launch(mode, kwargs["inputs"], kwargs["outputs"], data.nworld)
            calls.append(mode)
            return None

        with patch.object(wp, "launch", dispatch):
            yield
        if calls != [3, 4, 0, 1, 2]:
            raise RuntimeError(f"Unexpected Euler kernel sequence {calls}")

    def close(self):
        wp.synchronize()
        self.kernel.close()


def verify(cubin, report, model, scene):
    worlds = report["worlds"]
    engine, data = gpu_data(model, start_state(model, scene), worlds)
    stage = EulerStage(engine, data, cubin, report)
    original = wp.launch
    executions = [0] * len(NAMES)
    compared = [0] * len(NAMES)
    rng = np.random.default_rng(157)

    def dispatch(kernel, *args, **kwargs):
        mode = stage.routes.get(kernel)
        if mode is None:
            return original(kernel, *args, **kwargs)
        outputs = kwargs["outputs"]
        candidate = [wp.clone(output) for output in outputs]
        stage.launch(mode, kwargs["inputs"], candidate, worlds)
        reference = original(kernel, *args, **kwargs)
        np.testing.assert_array_equal(stage.status.numpy(), 0)
        for a, b in zip(candidate, outputs, strict=True):
            actual, expected = a.numpy(), b.numpy()
            np.testing.assert_array_equal(actual.view(np.uint32), expected.view(np.uint32), err_msg=NAMES[mode])
        executions[mode] += 1
        compared[mode] += outputs[0].size
        return reference

    try:
        with patch.object(wp, "launch", dispatch):
            for step in range(STEPS):
                if step % 4 == 0:
                    control = rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)
                    wp.copy(data.ctrl, wp.array(control))
                mjw.step(engine, data)
        if executions != [STEPS] * len(NAMES):
            raise RuntimeError(f"Expected one of each Euler stage per step, observed {executions}")
        return {
            "scene": scene, "worlds": worlds, "steps": STEPS,
            "stages": {name: dict(grid=launch["gridX"], threads=launch["blockX"], bit_exact_scalars=count,
                                  **stage.kernel.resources(function))
                       for name, launch, count, function in zip(NAMES, stage.launches, compared,
                                                                stage.functions, strict=True)},
        }
    finally:
        stage.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--cubin", type=Path)
    parser.add_argument("--xml", type=Path)
    parser.add_argument("--deployment", type=Path)
    args = parser.parse_args()
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    if (args.xml is None) != (args.deployment is None):
        parser.error("--xml and --deployment are required together for the GPU comparison")
    check_gpu_versions()
    with wp.ScopedDevice("cuda:0"):
        cubin = export(args) if args.cubin is None else args.cubin
        if args.deployment is None:
            print(cubin)
            return
        report = json.loads(args.deployment.read_text())
        for scene in ("free", "collision"):
            print(json.dumps(verify(cubin, report, load(args.xml.resolve()), scene)), flush=True)


if __name__ == "__main__":
    main()
