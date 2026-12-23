# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation

"""Replay one generated inertial-frame worker per body on resident physics buffers."""

import argparse
from contextlib import contextmanager
import ctypes as ct
import hashlib
import json
from pathlib import Path
from unittest.mock import patch

import mujoco
import mujoco_warp as mjw
from mujoco_warp._src import smooth
from mujoco_warp._src.types import DeterminismType
import numpy as np
import warp as wp

from cuda_replay import Kernel, dimensions, emit_cuda, export_resident_operators, resident_launch_geometry
from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

SOURCE = Path(__file__).resolve().parent
THREADS = 256
WARP_ENTRY = "_compute_body_inertial_frames"
RUMOCA_ENTRY = "RumocaResidentInertialFrame"


def export(args):
    signatures = (
        ("CENTER", [("real", [3]), ("real", [4]), ("real", [3])], [3]),
        ("ORIENTATION", [("real", [4]), ("real", [4])], [4]),
    )
    return export_resident_operators(
        args, SOURCE / "ResidentInertialFrame.mo", "resident-inertial-frame",
        SOURCE / "inertial_frames_resident.cu", "RMC_FRAME", signatures, args.sm,
    )


def export_parity(args):
    compact = (SOURCE / "warp_compact_functions.jinja").read_text()
    template = SOURCE / "warp_inertial_operators.cuh.jinja"
    generated = emit_cuda(args, SOURCE / "WarpInertialFrame.mo", "warp-inertial-frame",
                          {"warp_inertial_operators.cuh": compact + template.read_text()})
    return generated / "warp_inertial_operators.cuh"


@wp.func_native("return RMC_WARP_INERTIAL_DIRECTION(offset, orientation);")
def rotate_inertial_offset(offset: wp.vec3, orientation: wp.quat) -> wp.vec3:
    """Call the inertial direction operator emitted by Rumoca."""


@wp.func_native("return RMC_WARP_INERTIAL_TRANSLATION(position, offset);")
def translate_inertial_center(position: wp.vec3, offset: wp.vec3) -> wp.vec3:
    """Call the inertial center translation emitted by Rumoca."""


@wp.func_native("return RMC_WARP_INERTIAL_ORIENTATION(orientation, local_orientation);")
def rotate_principal_axes(orientation: wp.quat, local_orientation: wp.quat) -> wp.quat:
    """Call the principal-axis operator emitted by Rumoca."""


# Warp array routing follows MuJoCo Warp 4.1.0, smooth.py.
# Copyright 2025 The Newton Developers
def warp_inertial_frame(preamble):
    options = {"extra_build_options": wp.ModuleBuildOptions(extra_cuda_preamble=preamble.read_text())}

    @wp.kernel(module="unique", module_options=options)
    def inertial_frame(
        body_ipos: wp.array2d[wp.vec3],
        body_iquat: wp.array2d[wp.quat],
        xpos_in: wp.array2d[wp.vec3],
        xquat_in: wp.array2d[wp.quat],
        xipos_out: wp.array2d[wp.vec3],
        xiquat_out: wp.array2d[wp.quat],
    ):
        world, body = wp.tid()
        position = xpos_in[world, body]
        orientation = xquat_in[world, body]
        offset = rotate_inertial_offset(
            body_ipos[world % body_ipos.shape[0], body], orientation)
        xipos_out[world, body] = translate_inertial_center(position, offset)
        xiquat_out[world, body] = rotate_principal_axes(
            orientation, body_iquat[world % body_iquat.shape[0], body])

    return inertial_frame


@contextmanager
def replace_inertial_parity(preamble):
    candidate = warp_inertial_frame(preamble)
    original = wp.launch
    replacements = 0

    def dispatch(kernel, *args, **kwargs):
        nonlocal replacements
        if kernel is smooth._compute_body_inertial_frames:
            replacements += 1
            return original(candidate, *args, **kwargs)
        return original(kernel, *args, **kwargs)

    with patch.object(wp, "launch", dispatch):
        yield
    if replacements != 1:
        raise RuntimeError(f"Expected one inertial frame launch, replaced {replacements}")


class ResidentInertialFrames:
    def __init__(self, model, data, cubin, report=None):
        self.worlds, self.bodies = data.nworld, model.nbody
        self.shape = self.worlds, self.bodies
        if self.bodies <= 0 or self.worlds * self.bodies >= 2**31:
            raise RuntimeError("Inertial frame launch exceeds its signed lane extent")
        inputs = model.body_ipos, model.body_iquat, data.xpos, data.xquat
        outputs = data.xipos, data.xiquat
        self.arguments = self.bind(inputs, outputs)
        self.geometry = dimensions((self.worlds * self.bodies + THREADS - 1) // THREADS, THREADS)
        if report is not None:
            self.geometry = resident_launch_geometry(report, self.worlds, WARP_ENTRY, (self.bodies,), THREADS)
        self.kernel = Kernel(cubin, RUMOCA_ENTRY)

    def bind(self, inputs, outputs):
        local_center, local_orientation, position, orientation = inputs
        for buffer, dtype in zip((*inputs, *outputs), (wp.vec3, wp.quat) * 3, strict=True):
            if buffer.dtype != dtype or buffer.ndim != 2 or not buffer.is_contiguous or not buffer.shape[0]:
                raise RuntimeError("Expected contiguous Float32 inertial pose buffers")
        if (local_center.shape[1] != self.bodies or local_orientation.shape[1] != self.bodies
                or any(buffer.shape != self.shape for buffer in (position, orientation, *outputs))):
            raise RuntimeError("Inertial pose buffers disagree with the body or world count")
        return [
            ct.c_uint64(local_center.ptr), ct.c_uint(local_center.shape[0]),
            ct.c_uint64(local_orientation.ptr), ct.c_uint(local_orientation.shape[0]),
            *(ct.c_uint64(buffer.ptr) for buffer in (position, orientation, *outputs)),
            ct.c_uint(self.bodies), ct.c_uint(self.worlds),
        ]

    def check_geometry(self, kwargs):
        if kwargs["dim"] != self.shape or kwargs.get("block_dim", THREADS) != THREADS:
            raise RuntimeError("Unexpected Warp inertial frame launch geometry")

    @contextmanager
    def replace(self):
        original = wp.launch
        replacements = 0

        def dispatch(kernel, *args, **kwargs):
            nonlocal replacements
            if kernel is smooth._compute_body_inertial_frames:
                self.check_geometry(kwargs)
                actual = (*kwargs["inputs"], *kwargs["outputs"])
                if [arg.value for arg in self.bind(actual[:4], actual[4:])] != [arg.value for arg in self.arguments]:
                    raise RuntimeError("Warp changed the bound inertial pose buffers")
                self.kernel.launch(self.geometry, self.arguments)
                replacements += 1
                return None
            return original(kernel, *args, **kwargs)

        with patch.object(wp, "launch", dispatch):
            yield
        if replacements != 1:
            raise RuntimeError(f"Expected one inertial frame launch, replaced {replacements}")

    def close(self):
        wp.synchronize()
        self.kernel.close()


def verify(model, initial, artifact, worlds, report, warp_parity=False):
    engine, data = gpu_data(model, initial, worlds)
    engine.opt.deterministic = DeterminismType.ALL
    stage = None if warp_parity else ResidentInertialFrames(engine, data, artifact, report)
    parity_kernel = warp_inertial_frame(artifact) if warp_parity else None
    alternate = wp.empty_like(data.xipos), wp.empty_like(data.xiquat)
    original = wp.launch
    launches = 0

    def dispatch(kernel, *args, **kwargs):
        nonlocal launches
        if kernel is not smooth._compute_body_inertial_frames:
            return original(kernel, *args, **kwargs)
        if parity_kernel is not None:
            original(parity_kernel, *args, **(kwargs | {"outputs": alternate}))
        else:
            stage.check_geometry(kwargs)
            stage.kernel.launch(stage.geometry, stage.bind(kwargs["inputs"], alternate))
        result = original(kernel, *args, **kwargs)
        for observed, expected in zip(alternate, kwargs["outputs"], strict=True):
            wanted = expected.numpy()
            if not np.isfinite(wanted).all():
                raise RuntimeError(f"Nonfinite reference pose in launch {launches + 1}")
            np.testing.assert_array_equal(observed.numpy().view(np.uint32), wanted.view(np.uint32),
                                          err_msg=f"Inertial pose launch {launches + 1}")
        launches += 1
        return result

    try:
        rng = np.random.default_rng(157)
        with patch.object(wp, "launch", dispatch):
            for step in range(STEPS):
                if model.nu and step % 4 == 0:
                    wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
                mjw.step(engine, data)
        if launches != STEPS:
            raise RuntimeError(f"Expected {STEPS} inertial frame launches, checked {launches}")
        return dict(worlds=worlds, bodies=model.nbody, dofs=model.nv, steps=STEPS,
                    bit_exact_scalars=launches * worlds * model.nbody * 7, warp_parity=warp_parity,
                    launch=stage.geometry if stage else dimensions((worlds * model.nbody + THREADS - 1) // THREADS, THREADS),
                    resources=stage.kernel.resources() if stage else None)
    finally:
        if stage is not None:
            stage.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("xml", type=Path, nargs="+", help="MJCF fixtures to check with the same cubin")
    parser.add_argument("--agibot-deployment", type=Path, help="Use the pinned SONIC 089 fixture and launch report")
    backend = parser.add_mutually_exclusive_group()
    backend.add_argument("--cubin", type=Path)
    backend.add_argument("--warp-parity", action="store_true", help="Build and check the Warp-compatible launch")
    backend.add_argument("--parity-preamble", type=Path, help="Check a previously generated Warp-compatible preamble")
    parser.add_argument("--worlds", type=int, default=320)
    args = parser.parse_args()
    if args.worlds < 1 or (args.agibot_deployment is not None and len(args.xml) != 1):
        parser.error("Expected a positive batch and one XML for a pinned AgiBot replay")
    args.compiler, args.msl = args.compiler.resolve(), args.msl.resolve()
    report = json.loads(args.agibot_deployment.read_text()) if args.agibot_deployment is not None else None
    check_gpu_versions()
    with wp.ScopedDevice("cuda:0") as device:
        args.sm = device.arch
        if report is not None and report["fixture"]["cuda_sm"] != args.sm:
            parser.error("The deployment report targets a different GPU architecture")
        warp_parity = args.warp_parity or args.parity_preamble is not None
        artifact = args.parity_preamble or args.cubin or (export_parity(args) if warp_parity else export(args))
        for source in args.xml:
            xml = source.resolve()
            if report is not None and hashlib.sha256(xml.read_bytes()).hexdigest() != report["model_sha256"]:
                parser.error("The SONIC 089 XML does not match the Warp deployment")
            model = load(xml) if report is not None else mujoco.MjModel.from_xml_path(str(xml))
            initial = start_state(model, report["scene"]) if report is not None else mujoco.MjData(model)
            if report is None:
                mujoco.mj_forward(model, initial)
            print(json.dumps(dict(fixture=xml.name, **verify(model, initial, artifact, args.worlds, report, warp_parity))),
                  flush=True)


if __name__ == "__main__":
    main()
