"""Replay the three generated momentum launches used by SONIC 089's sensors."""

# SPDX-License-Identifier: Apache-2.0
# Launch and publication logic adapted from MuJoCo Warp 4.1.0, smooth.py.
# Copyright 2025 The Newton Developers.

import argparse
from contextlib import contextmanager
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import smooth
import numpy as np
import warp as wp

from cuda_replay import emit_resident_operators
from reference import STEPS, check_gpu_versions, gpu_data, load, self_contact_state

BLOCK = 256
OUTPUT_FIELDS = ("subtree_linvel", "subtree_angmom", "sensordata")


def emit_preamble(args):
    real = ("real", [])
    vec3 = ("real", [3])
    vec6 = ("real", [6])
    fixture = Path(__file__).with_name("Agibot089SubtreeMomentum.mo")
    generated, operators = emit_resident_operators(
        args, fixture, "agibot-089-subtree-momentum", "RMC_MOM",
        [("BODY", [vec6, vec3, vec3, ("real", [4]), vec3, real], [6]),
         ("SUM", [vec6, vec6, vec3], [6]),
         ("VELOCITY", [vec3, real], [3]),
         ("WORLD_LINEAR", [vec3, vec3, real], [3]),
         ("WORLD_ANGULAR", [vec3, vec3, vec3, vec3, vec3, real], [3])],
    )
    preamble = generated / "subtree_momentum.cuh"
    preamble.write_text(operators + "\n")
    return preamble


@wp.func_native(r"""
    const float rotation[] = {orientation.x, orientation.y, orientation.z, orientation.w};
    const void* inputs[] = {velocity.c, position.c, origin.c, rotation, inertia.c, &mass};
    wp::spatial_vector result;
    void* outputs[] = {result.c};
    if (RMC_MOM_BODY(inputs, outputs, nullptr) != 0) return wp::spatial_vector(NAN);
    return result;
""")
def body_momentum(velocity: wp.spatial_vector, position: wp.vec3, origin: wp.vec3, orientation: wp.quat,
                  inertia: wp.vec3, mass: float) -> wp.spatial_vector:
    """Compute body angular and linear momentum in the world axes."""


@wp.func_native(r"""
    const void* inputs[] = {prior.c, momentum.c, offset.c};
    wp::spatial_vector result;
    void* outputs[] = {result.c};
    if (RMC_MOM_SUM(inputs, outputs, nullptr) != 0) return wp::spatial_vector(NAN);
    return result;
""")
def add_body_momentum(prior: wp.spatial_vector, momentum: wp.spatial_vector, offset: wp.vec3) -> wp.spatial_vector:
    """Shift one body's momentum to a subtree center and accumulate it."""


@wp.func_native(r"""
    const void* inputs[] = {momentum.c, &mass};
    wp::vec3 result;
    void* outputs[] = {result.c};
    if (RMC_MOM_VELOCITY(inputs, outputs, nullptr) != 0) return wp::vec3(NAN);
    return result;
""")
def center_velocity(momentum: wp.vec3, mass: float) -> wp.vec3:
    """Divide the linear momentum by the guarded mass."""


@wp.func_native(r"""
    const void* inputs[] = {prior.c, velocity.c, &mass};
    wp::vec3 result;
    void* outputs[] = {result.c};
    if (RMC_MOM_WORLD_LINEAR(inputs, outputs, nullptr) != 0) return wp::vec3(NAN);
    return result;
""")
def add_root_linear(prior: wp.vec3, velocity: wp.vec3, mass: float) -> wp.vec3:
    """Recover and accumulate a tree root's linear momentum."""


@wp.func_native(r"""
    const void* inputs[] = {prior.c, momentum.c, offset.c, velocity.c, world_velocity.c, &mass};
    wp::vec3 result;
    void* outputs[] = {result.c};
    if (RMC_MOM_WORLD_ANGULAR(inputs, outputs, nullptr) != 0) return wp::vec3(NAN);
    return result;
""")
def add_root_angular(prior: wp.vec3, momentum: wp.vec3, offset: wp.vec3, velocity: wp.vec3,
                     world_velocity: wp.vec3, mass: float) -> wp.vec3:
    """Shift a root subtree's angular momentum to the world subtree center."""


def momentum_kernels(options):
    @wp.kernel(module="unique", module_options=options)
    def _rumoca_subtree_vel_forward(
        root: wp.array[int], mass: wp.array2d[float], inertia: wp.array2d[wp.vec3], position: wp.array2d[wp.vec3],
        orientation: wp.array2d[wp.quat], center: wp.array2d[wp.vec3], velocity: wp.array2d[wp.spatial_vector],
        momentum: wp.array2d[wp.spatial_vector],
    ):
        world, body = wp.tid()
        momentum[world, body] = body_momentum(
            velocity[world, body], position[world, body], center[world, root[body]],
            orientation[world, body], inertia[world % inertia.shape[0], body], mass[world % mass.shape[0], body],
        )

    @wp.kernel(module="unique", module_options=options)
    def _rumoca_subtree_momentum(
        mass: wp.array2d[float], size: wp.array[int], position: wp.array2d[wp.vec3], center: wp.array2d[wp.vec3],
        momentum: wp.array2d[wp.spatial_vector], linear: wp.array2d[wp.vec3], angular: wp.array2d[wp.vec3],
    ):
        world, body = wp.tid()
        if body == 0:
            return
        current = wp.spatial_vector()
        for descendant in range(body, body + size[body]):
            offset = position[world, descendant] - center[world, body]
            current = add_body_momentum(current, momentum[world, descendant], offset)
        linear[world, body] = center_velocity(wp.spatial_bottom(current), mass[world % mass.shape[0], body])
        angular[world, body] = wp.spatial_top(current)

    @wp.kernel(module="unique", module_options=options)
    def _rumoca_subtree_momentum_world(
        bodies: int, mass: wp.array2d[float], size: wp.array[int], center: wp.array2d[wp.vec3],
        linear: wp.array2d[wp.vec3], angular: wp.array2d[wp.vec3], momentum: wp.array2d[wp.spatial_vector],
        linear_out: wp.array2d[wp.vec3], angular_out: wp.array2d[wp.vec3],
    ):
        world = wp.tid()
        mass_world = world % mass.shape[0]
        linmom = wp.spatial_bottom(momentum[world, 0])
        root = int(1)
        while root < bodies:
            linmom = add_root_linear(linmom, linear[world, root], mass[mass_world, root])
            root += size[root]
        linvel = center_velocity(linmom, mass[mass_world, 0])
        angmom = wp.spatial_top(momentum[world, 0])
        root = int(1)
        while root < bodies:
            angmom = add_root_angular(angmom, angular[world, root], center[world, root] - center[world, 0],
                                      linear[world, root], linvel, mass[mass_world, root])
            root += size[root]
        linear_out[world, 0] = linvel
        angular_out[world, 0] = angmom

    return _rumoca_subtree_vel_forward, _rumoca_subtree_momentum, _rumoca_subtree_momentum_world


class SubtreeMomentumStage:
    def __init__(self, model, data, preamble):
        if model.nbody != 47:
            raise RuntimeError("Expected the SONIC 089 tree")
        options = {
            "enable_backward": False,
            "extra_build_options": wp.ModuleBuildOptions(extra_cuda_preamble=preamble.read_text()),
        }
        body, subtree, world = momentum_kernels(options)
        self.kernels = {
            smooth._subtree_vel_forward: (body, (data.nworld, model.nbody)),
            smooth._subtree_momentum: (subtree, (data.nworld, model.nbody)),
            smooth._subtree_momentum_world: (world, data.nworld),
        }
        for generated, _ in self.kernels.values():
            wp.load_module(module=generated.module, device=data.xpos.device, block_dim=BLOCK)

    def substitute(self, kernel, kwargs):
        generated, dim = self.kernels[kernel]
        if kwargs["dim"] != dim or kwargs.get("block_dim", BLOCK) != BLOCK:
            raise RuntimeError(f"Unexpected momentum launch for {kernel.key}")
        return generated

    @contextmanager
    def replace(self):
        launch = wp.launch

        def dispatch(kernel, *args, **kwargs):
            if kernel in self.kernels:
                kernel = self.substitute(kernel, kwargs)
            return launch(kernel, *args, **kwargs)

        with patch.object(wp, "launch", dispatch):
            yield


def verify(preamble, model, worlds):
    engine, data = gpu_data(model, self_contact_state(model), worlds)
    stage = SubtreeMomentumStage(engine, data, preamble)
    launch = wp.launch
    counts = dict.fromkeys((kernel.key for kernel in stage.kernels), 0)
    rng = np.random.default_rng(157)

    def dispatch(kernel, *args, **kwargs):
        if kernel not in stage.kernels:
            return launch(kernel, *args, **kwargs)
        generated = stage.substitute(kernel, kwargs)
        outputs = kwargs["outputs"]
        scratch = [wp.clone(value) for value in outputs]
        launch(generated, *args, **dict(kwargs, outputs=scratch))
        result = launch(kernel, *args, **kwargs)
        for baseline, generated_output in zip(outputs, scratch, strict=True):
            left, right = baseline.numpy(), generated_output.numpy()
            if not np.isfinite(right).all():
                raise RuntimeError(f"Nonfinite generated momentum output for {kernel.key}")
            np.testing.assert_array_equal(right.view(np.uint32), left.view(np.uint32), err_msg=kernel.key)
            counts[kernel.key] += right.size
        return result

    with patch.object(wp, "launch", dispatch):
        for step in range(STEPS):
            if step % 4 == 0:
                wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
            mjw.step(engine, data)
        # Cover full spatial velocities and orientations independently of the initial pose.
        velocities = rng.normal(0, 2, (*data.cvel.shape, 6)).astype(np.float32)
        rotations = rng.normal(0, 1, (*data.xiquat.shape, 4)).astype(np.float32)
        rotations /= np.linalg.norm(rotations, axis=2, keepdims=True)
        wp.copy(data.cvel, wp.array(velocities, dtype=wp.spatial_vector))
        wp.copy(data.xiquat, wp.array(rotations, dtype=wp.quat))
        smooth.subtree_vel(engine, data)
    if not all(counts.values()):
        raise RuntimeError(f"Expected all momentum launches, found {counts}")
    return dict(worlds=worlds, steps=STEPS, threads=BLOCK, bit_exact_values=counts)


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
