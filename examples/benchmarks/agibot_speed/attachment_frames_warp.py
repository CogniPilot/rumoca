"""Replay the generated geometry, site and light frames for SONIC 089."""

# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation
# Launch and publication logic adapted from MuJoCo Warp 4.1.0, smooth.py.
# Copyright 2025 The Newton Developers.

import argparse
from contextlib import contextmanager
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import smooth
from mujoco_warp._src.types import CamLightType
import numpy as np
import warp as wp

from cuda_replay import emit_resident_operators
from inertial_frames_resident import rotate_inertial_offset, rotate_principal_axes, translate_inertial_center
from reference import STEPS, check_gpu_versions, gpu_data, load, self_contact_state

BLOCK = 256
OUTPUT_FIELDS = ("geom_xpos", "geom_xquat", "site_xpos", "site_xquat", "light_xpos", "light_xdir")


def emit_preamble(args):
    vector = ("real", [3])
    quat = ("real", [4])
    fixture = Path(__file__).with_name("Agibot089AttachmentFrames.mo")
    generated, operators = emit_resident_operators(
        args, fixture, "agibot-089-attachment-frames", "RMC_ATTACHMENT",
        [("POINT", [vector, quat, vector], [3]), ("QUAT", [quat, quat], [4]),
         ("LIGHT", [vector, vector, quat, vector, ("boolean", [])], [3])],
    )
    preamble = generated / "attachment_frames.cuh"
    preamble.write_text(operators + "\n")
    return preamble


@wp.func_native(r"""
    const float parent[] = {orientation.x, orientation.y, orientation.z, orientation.w};
    const void* inputs[] = {position.c, parent, local_position.c};
    wp::vec3 result;
    void* outputs[] = {result.c};
    if (RMC_ATTACHMENT_POINT(inputs, outputs, nullptr) != 0) return wp::vec3(NAN);
    return result;
""")
def transform_point(position: wp.vec3, orientation: wp.quat, local_position: wp.vec3) -> wp.vec3:
    """Apply the parent pose to a body-local position in scalar-first convention."""


@wp.func_native(r"""
    const float parent[] = {orientation.x, orientation.y, orientation.z, orientation.w};
    const float local[] = {local_orientation.x, local_orientation.y, local_orientation.z, local_orientation.w};
    const void* inputs[] = {parent, local};
    float result[4];
    void* outputs[] = {result};
    if (RMC_ATTACHMENT_QUAT(inputs, outputs, nullptr) != 0) return wp::quat(NAN, NAN, NAN, NAN);
    return wp::quat(result[0], result[1], result[2], result[3]);
""")
def transform_quaternion(orientation: wp.quat, local_orientation: wp.quat) -> wp.quat:
    """Compose scalar-first body and attachment quaternions."""


@wp.func_native(r"""
    const float parent[] = {orientation.x, orientation.y, orientation.z, orientation.w};
    const void* inputs[] = {target.c, origin.c, parent, local_direction.c, &track};
    wp::vec3 result;
    void* outputs[] = {result.c};
    if (RMC_ATTACHMENT_LIGHT(inputs, outputs, nullptr) != 0) return wp::vec3(NAN);
    return result;
""")
def light_direction(target: wp.vec3, origin: wp.vec3, orientation: wp.quat,
                    local_direction: wp.vec3, track: bool) -> wp.vec3:
    """Normalize the body-fixed or center-tracking light direction."""


@wp.func
def write_frame(
    world: int, attachment: int, body: int, local_pos: wp.array2d[wp.vec3], local_quat: wp.array2d[wp.quat],
    xpos: wp.array2d[wp.vec3], xquat: wp.array2d[wp.quat], point: wp.array2d[wp.vec3], rotation: wp.array2d[wp.quat],
):
    orientation = xquat[world, body]
    point[world, attachment] = transform_point(xpos[world, body], orientation,
                                               local_pos[world % local_pos.shape[0], attachment])
    rotation[world, attachment] = transform_quaternion(orientation, local_quat[world % local_quat.shape[0], attachment])


def frame_kernels(options):
    @wp.kernel(module="unique", module_options=options)
    def _rumoca_geom_frames(
        body_rootid: wp.array[int], body_weldid: wp.array[int], body_mocapid: wp.array[int], geom_bodyid: wp.array[int],
        geom_pos: wp.array2d[wp.vec3], geom_quat: wp.array2d[wp.quat], xpos: wp.array2d[wp.vec3],
        xquat: wp.array2d[wp.quat], point: wp.array2d[wp.vec3], rotation: wp.array2d[wp.quat],
    ):
        world, geom = wp.tid()
        body = geom_bodyid[geom]
        if body_weldid[body] == 0 and body_mocapid[body_rootid[body]] == -1:
            return
        write_frame(world, geom, body, geom_pos, geom_quat, xpos, xquat, point, rotation)

    @wp.kernel(module="unique", module_options=options)
    def _rumoca_site_frames(
        site_bodyid: wp.array[int], site_pos: wp.array2d[wp.vec3], site_quat: wp.array2d[wp.quat],
        xpos: wp.array2d[wp.vec3], xquat: wp.array2d[wp.quat], point: wp.array2d[wp.vec3], rotation: wp.array2d[wp.quat],
    ):
        world, site = wp.tid()
        write_frame(world, site, site_bodyid[site], site_pos, site_quat, xpos, xquat, point, rotation)

    @wp.kernel(module="unique", module_options=options)
    def _rumoca_light_frames(
        mode: wp.array[int], bodyid: wp.array[int], targetbodyid: wp.array[int],
        local_pos: wp.array2d[wp.vec3], local_dir: wp.array2d[wp.vec3],
        xpos: wp.array2d[wp.vec3], xquat: wp.array2d[wp.quat], subtree_com: wp.array2d[wp.vec3],
        point: wp.array2d[wp.vec3], direction: wp.array2d[wp.vec3],
    ):
        world, light = wp.tid()
        parent = bodyid[light]
        orientation = xquat[world, parent]
        origin = transform_point(xpos[world, parent], orientation, local_pos[world % local_pos.shape[0], light])
        track = mode[light] == CamLightType.TARGETBODYCOM.value
        target = subtree_com[world, targetbodyid[light]] if track else wp.vec3(0.0)
        point[world, light] = origin
        direction[world, light] = light_direction(target, origin, orientation,
                                                  local_dir[world % local_dir.shape[0], light], track)

    return _rumoca_geom_frames, _rumoca_site_frames, _rumoca_light_frames


@wp.func_native("return RMC_WARP_LIGHT_OFFSET(target, origin);")
def warp_light_offset(target: wp.vec3, origin: wp.vec3) -> wp.vec3:
    """Call the Modelica target offset operator."""


@wp.func_native("RMC_WARP_LIGHT_NORMALIZE(direction);")
def warp_normalize_light(direction: wp.vec3) -> wp.vec3:
    """Call the Modelica direction normalization operator."""


def parity_frame_kernels(preamble):
    options = {"extra_build_options": wp.ModuleBuildOptions(extra_cuda_preamble=preamble.read_text())}

    @wp.kernel(module="unique", module_options=options)
    def geom_frame(
        body_rootid: wp.array[int], body_weldid: wp.array[int], body_mocapid: wp.array[int], geom_bodyid: wp.array[int],
        geom_pos: wp.array2d[wp.vec3], geom_quat: wp.array2d[wp.quat], xpos_in: wp.array2d[wp.vec3],
        xquat_in: wp.array2d[wp.quat], geom_xpos_out: wp.array2d[wp.vec3], geom_xquat_out: wp.array2d[wp.quat],
    ):
        world, geom = wp.tid()
        body = geom_bodyid[geom]
        if body_weldid[body] == 0 and body_mocapid[body_rootid[body]] == -1:
            return
        position = xpos_in[world, body]
        orientation = xquat_in[world, body]
        offset = rotate_inertial_offset(geom_pos[world % geom_pos.shape[0], geom], orientation)
        geom_xpos_out[world, geom] = translate_inertial_center(position, offset)
        geom_xquat_out[world, geom] = rotate_principal_axes(orientation, geom_quat[world % geom_quat.shape[0], geom])

    @wp.kernel(module="unique", module_options=options)
    def site_frame(
        site_bodyid: wp.array[int], site_pos: wp.array2d[wp.vec3], site_quat: wp.array2d[wp.quat],
        xpos_in: wp.array2d[wp.vec3], xquat_in: wp.array2d[wp.quat],
        site_xpos_out: wp.array2d[wp.vec3], site_xquat_out: wp.array2d[wp.quat],
    ):
        world, site = wp.tid()
        body = site_bodyid[site]
        position = xpos_in[world, body]
        orientation = xquat_in[world, body]
        offset = rotate_inertial_offset(site_pos[world % site_pos.shape[0], site], orientation)
        site_xpos_out[world, site] = translate_inertial_center(position, offset)
        site_xquat_out[world, site] = rotate_principal_axes(orientation, site_quat[world % site_quat.shape[0], site])

    @wp.kernel(module="unique", module_options=options)
    def light_frame(
        light_mode: wp.array[int], light_bodyid: wp.array[int], light_targetbodyid: wp.array[int],
        light_pos: wp.array2d[wp.vec3], light_dir: wp.array2d[wp.vec3], light_poscom0: wp.array2d[wp.vec3],
        light_pos0: wp.array2d[wp.vec3], light_dir0: wp.array2d[wp.vec3], xpos_in: wp.array2d[wp.vec3],
        xquat_in: wp.array2d[wp.quat], subtree_com_in: wp.array2d[wp.vec3],
        light_xpos_out: wp.array2d[wp.vec3], light_xdir_out: wp.array2d[wp.vec3],
    ):
        world, light = wp.tid()
        position_world = world % light_pos.shape[0]
        direction_world = world % light_dir.shape[0]
        is_target = (light_mode[light] == CamLightType.TARGETBODY) or (
            light_mode[light] == CamLightType.TARGETBODYCOM)
        invalid_target = is_target and (light_targetbodyid[light] < 0)
        if invalid_target:
            body = light_bodyid[light]
            position = xpos_in[world, body]
            orientation = xquat_in[world, body]
            light_xpos_out[world, light] = translate_inertial_center(
                position, rotate_inertial_offset(light_pos[position_world, light], orientation))
            light_xdir_out[world, light] = rotate_inertial_offset(light_dir[direction_world, light], orientation)
            return
        elif light_mode[light] == CamLightType.TRACK:
            light_xdir_out[world, light] = light_dir0[world % light_dir0.shape[0], light]
            body_position = xpos_in[world, light_bodyid[light]]
            light_xpos_out[world, light] = translate_inertial_center(
                body_position, light_pos0[world % light_pos0.shape[0], light])
        elif light_mode[light] == CamLightType.TRACKCOM:
            light_xdir_out[world, light] = light_dir0[world % light_dir0.shape[0], light]
            light_xpos_out[world, light] = translate_inertial_center(
                subtree_com_in[world, light_bodyid[light]], light_poscom0[world % light_poscom0.shape[0], light])
        elif light_mode[light] == CamLightType.TARGETBODY or light_mode[light] == CamLightType.TARGETBODYCOM:
            body = light_bodyid[light]
            position = xpos_in[world, body]
            orientation = xquat_in[world, body]
            light_xpos_out[world, light] = translate_inertial_center(
                position, rotate_inertial_offset(light_pos[position_world, light], orientation))
            target = xpos_in[world, light_targetbodyid[light]]
            if light_mode[light] == CamLightType.TARGETBODYCOM:
                target = subtree_com_in[world, light_targetbodyid[light]]
            light_xdir_out[world, light] = warp_light_offset(target, light_xpos_out[world, light])
        else:
            body = light_bodyid[light]
            position = xpos_in[world, body]
            orientation = xquat_in[world, body]
            light_xpos_out[world, light] = translate_inertial_center(
                position, rotate_inertial_offset(light_pos[position_world, light], orientation))
            light_xdir_out[world, light] = rotate_inertial_offset(light_dir[direction_world, light], orientation)

        light_xdir_out[world, light] = warp_normalize_light(light_xdir_out[world, light])

    return {
        smooth._geom_local_to_global: geom_frame,
        smooth._site_local_to_global: site_frame,
        smooth._light_local_to_global: light_frame,
    }


@contextmanager
def replace_attachment_parity(preamble):
    candidates = parity_frame_kernels(preamble)
    original = wp.launch

    def dispatch(kernel, *args, **kwargs):
        return original(candidates.get(kernel, kernel), *args, **kwargs)

    with patch.object(wp, "launch", dispatch):
        yield


class AttachmentStage:
    def __init__(self, model, data, preamble):
        mode = model.light_mode.numpy()
        tracking = mode == CamLightType.TARGETBODYCOM
        if (
            (model.ngeom, model.nsite, model.nlight, model.ncam) != (66, 4, 2, 0)
            or np.any((mode != CamLightType.FIXED) & ~tracking)
            or np.any(model.light_targetbodyid.numpy()[tracking] < 0)
        ):
            raise RuntimeError("Expected SONIC 089's geometry, sites, and fixed and center-tracking lights")
        options = {
            "enable_backward": False,
            "extra_build_options": wp.ModuleBuildOptions(extra_cuda_preamble=preamble.read_text()),
        }
        geom, site, light = frame_kernels(options)
        self.kernels = {
            smooth._geom_local_to_global: (geom, model.ngeom, tuple(range(8))),
            smooth._site_local_to_global: (site, model.nsite, tuple(range(5))),
            smooth._light_local_to_global: (light, model.nlight, (0, 1, 2, 3, 4, 8, 9, 10)),
        }
        self.worlds = data.nworld
        for generated, _, _ in self.kernels.values():
            wp.load_module(module=generated.module, device=data.xpos.device, block_dim=BLOCK)

    def substitute(self, kernel, kwargs):
        generated, points, inputs = self.kernels[kernel]
        if kwargs["dim"] != (self.worlds, points) or kwargs.get("block_dim", BLOCK) != BLOCK:
            raise RuntimeError(f"Unexpected attachment launch for {kernel.key}")
        return generated, dict(kwargs, inputs=[kwargs["inputs"][index] for index in inputs])

    @contextmanager
    def replace(self):
        launch = wp.launch

        def dispatch(kernel, *args, **kwargs):
            if kernel in self.kernels:
                kernel, kwargs = self.substitute(kernel, kwargs)
            return launch(kernel, *args, **kwargs)

        with patch.object(wp, "launch", dispatch):
            yield


def verify(preamble, model, worlds):
    engine, data = gpu_data(model, self_contact_state(model), worlds)
    stage = AttachmentStage(engine, data, preamble)
    launch = wp.launch
    counts = dict.fromkeys((kernel.key for kernel in stage.kernels), 0)
    rng = np.random.default_rng(157)

    def dispatch(kernel, *args, **kwargs):
        if kernel not in stage.kernels:
            return launch(kernel, *args, **kwargs)
        generated, options = stage.substitute(kernel, kwargs)
        outputs = options["outputs"]
        actual = [wp.clone(value) for value in outputs]
        launch(generated, *args, **dict(options, outputs=actual))
        result = launch(kernel, *args, **kwargs)
        for original, candidate in zip(outputs, actual, strict=True):
            expected = original.numpy()
            observed = candidate.numpy()
            if not np.isfinite(observed).all():
                raise RuntimeError(f"Nonfinite generated output for {kernel.key}")
            np.testing.assert_array_equal(observed.view(np.uint32), expected.view(np.uint32), err_msg=kernel.key)
            counts[kernel.key] += observed.size
        return result

    with patch.object(wp, "launch", dispatch):
        for step in range(STEPS):
            if step % 4 == 0:
                wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
            mjw.step(engine, data)
        # Check the contraction order outside the small range of the standing pose.
        light, = np.flatnonzero(model.light_mode == CamLightType.TARGETBODYCOM)
        target_body = model.light_targetbodyid[light]
        centers = data.subtree_com.numpy()
        centers[:, target_body] = rng.normal(0, 10, (worlds, 3))
        centers[0, target_body] = data.light_xpos.numpy()[0, light]
        wp.copy(data.subtree_com, wp.array(centers, dtype=wp.vec3))
        smooth.camlight(engine, data)
    np.testing.assert_array_equal(data.light_xdir.numpy()[0, light], [1, 0, 0])
    if not all(counts.values()):
        raise RuntimeError("Expected all three attachment launches")
    return dict(worlds=worlds, steps=STEPS, block=BLOCK, bit_exact_values=counts)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("xml", type=Path)
    parser.add_argument("--worlds", type=int, default=1024)
    parser.add_argument("--preamble", type=Path)
    args = parser.parse_args()
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    if args.worlds < 1:
        parser.error("--worlds must be positive")
    check_gpu_versions()
    with wp.ScopedDevice("cuda:0"):
        preamble = args.preamble if args.preamble is not None else emit_preamble(args)
        print(json.dumps(verify(preamble, load(args.xml.resolve()), args.worlds)), flush=True)


if __name__ == "__main__":
    main()
