# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Check and substitute only MuJoCo Warp's implicit-fast velocity derivative."""

import argparse
from contextlib import contextmanager
from copy import copy
import ctypes as c
from importlib.metadata import version
import json
import os
from pathlib import Path
from statistics import median
from unittest.mock import patch

import numpy as np
import warp as wp
from mujoco_warp._src import derivative
from mujoco_warp._src.types import BiasType, DynType, GainType, IntegratorType, TrnType


def check_plant(model):
    """Require the zero actuator-velocity branch of 3.8.1 derivative.py."""
    pins = {"mujoco-warp": "3.8.1", "warp-lang": "1.12.0", "mjlab": "1.3.0", "mujoco": "3.10.0"}
    for package, expected in pins.items():
        if version(package) != expected:
            raise ValueError(f"Expected {package} {expected}, got {version(package)}")
    if (model.nq, model.nv, model.nu, model.na) != (22, 21, 15, 0):
        raise ValueError("Expected the 15-motor Pollen model")
    if model.is_sparse or model.ntendon or model.nflex or model.has_fluid:
        raise ValueError("Expected dense inertia with no tendons, flexes or fluids")
    if model.opt.integrator != IntegratorType.IMPLICITFAST or model.opt.disableflags:
        raise ValueError("Expected implicit-fast integration and the default enablement")
    for field, allowed in (
        ("actuator_trntype", [TrnType.JOINT, TrnType.JOINTINPARENT]),
        ("actuator_dyntype", [DynType.NONE]),
        ("actuator_gaintype", [GainType.FIXED]),
        ("actuator_biastype", [BiasType.NONE]),
    ):
        values = getattr(model, field).numpy()
        if values.shape != (model.nu,) or not np.isin(values, allowed).all():
            raise ValueError(f"Unsupported Pollen torque motor in {field}")
    if np.any(model.dof_dampingpoly.numpy() != 0):
        raise ValueError("Nonlinear velocity damping requires the full Warp derivative")
    step = model.opt.timestep.numpy()
    if not np.all(np.isfinite(step) & (step > 0)):
        raise ValueError("Expected finite positive timesteps")


def source_table(model, pitch):
    """Match io.py's ancestor walk exactly, including zero-filled padding."""
    if not model.nv <= pitch <= 46340:
        raise ValueError("Dense matrix offsets must fit signed int32")
    parents = model.dof_parentid.numpy()
    if parents.shape != (model.nv,) or np.any((parents < -1) | (parents >= np.arange(model.nv))):
        raise ValueError("Expected topologically ordered degrees of freedom")
    pairs = []
    table = np.full((pitch, pitch), -1, dtype=np.int32)
    for row in range(model.nv):
        col = row
        while col >= 0:
            pairs.append((row, col))
            table[row, col] = table[col, row] = -2 if row == col else row * pitch + col
            col = int(parents[col])
    if pairs != list(zip(model.qM_fullm_i.numpy(), model.qM_fullm_j.numpy(), strict=True)):
        raise ValueError("Warp's dense mass matrix coordinates differ from the joint tree")
    return table


def require_bits(expected, actual):
    left = expected.numpy()
    right = actual.numpy()
    if not np.isfinite(left).all():
        raise ValueError("Non-finite reference inertia")
    mismatches = np.flatnonzero(left.view(np.uint32) != right.view(np.uint32))
    if mismatches.size:
        pos = np.unravel_index(mismatches[0], left.shape)
        raise AssertionError(
            f"{mismatches.size} differing floats, first at {pos}, "
            f"Warp {left.view(np.uint32)[pos]:08x}, Rumoca {right.view(np.uint32)[pos]:08x}"
        )


class CompiledDerivative:
    def __init__(self, model, data, cubin):
        check_plant(model)
        self.device = data.qM.device
        self.worlds, self.pitch, columns = data.qM.shape
        if not self.device.is_cuda or self.worlds != data.nworld or not 0 < self.worlds < 2**31:
            raise ValueError("Expected a positive CUDA world count")
        if self.pitch != columns:
            raise ValueError("Expected a square dense inertia matrix")
        self.source = wp.array(source_table(model, self.pitch), dtype=wp.int32, device=self.device)
        self.driver = c.CDLL("libcuda.so.1")
        self.module = c.c_void_p()
        self.kernel = c.c_void_p()
        self.call("cuModuleLoad", c.byref(self.module), os.fsencode(cubin))

    def call(self, name, *args):
        status = getattr(self.driver, name)(*args)
        if status:
            message = c.c_char_p()
            self.driver.cuGetErrorString(status, c.byref(message))
            raise RuntimeError(f"{name}: {message.value!r}")

    def inputs(self, model, data, out):
        n, nv, pitch = self.worlds, model.nv, self.pitch
        matrix = (n, pitch, pitch)
        arrays = (
            (data.qM, matrix, wp.float32),
            (model.dof_damping, (None, nv), wp.float32),
            (model.opt.timestep, (None,), wp.float32),
            (data.qvel, (n, nv), wp.float32),
            (model.dof_dampingpoly, (None, nv), wp.vec2),
            (self.source, (pitch, pitch), wp.int32),
            (out, matrix, wp.float32),
        )
        for index, (a, shape, dtype) in enumerate(arrays):
            count = a.shape[0]
            expected = (count, *shape[1:]) if shape[0] is None else shape
            size = 8 if dtype == wp.vec2 else 4
            if (a.device != self.device or not a.is_contiguous or a.dtype != dtype or
                    a.shape != expected or not 0 < count < 2**32 or not a.ptr or a.ptr % size):
                raise ValueError(f"Expected aligned contiguous {dtype} {expected} on {self.device}")
            if index < len(arrays) - 1 and a.ptr < out.ptr + out.size * 4 and out.ptr < a.ptr + a.size * size:
                raise ValueError("Derivative output aliases an input")
        return tuple(a for a, _, _ in arrays)

    def launch(self, model, data, out):
        arrays = self.inputs(model, data, out)
        counts = (model.nv, self.pitch, arrays[1].shape[0], arrays[2].shape[0], arrays[4].shape[0], self.fused)
        values = [c.c_uint64(a.ptr) for a in arrays] + [c.c_uint(i) for i in counts]
        args = (c.c_void_p * len(values))(*(c.addressof(value) for value in values))
        self.call(
            "cuLaunchKernel", self.kernel, self.worlds, 1, 1, 128, 1, 1, 0,
            c.c_void_p(wp.get_stream(self.device).cuda_stream), args, None,
        )

    def check(self, model, data, expected):
        actual = wp.empty_like(expected)
        actual.fill_(float("nan"))
        self.launch(model, data, actual)
        require_bits(expected, actual)

    def calibrate(self, model, data):
        """Resolve contraction with disjoint probe inputs before checking live states."""
        self.call("cuModuleGetFunction", c.byref(self.kernel), self.module, b"pollen_implicit_derivative")
        m, d = copy(model), copy(data)
        rng = np.random.default_rng(731)
        rates = rng.uniform(0.1, 1.0, model.dof_damping.shape).astype(np.float32)
        mass = rng.uniform(-0.002, 0.002, data.qM.shape).astype(np.float32)
        # Include signed zeros, nonzero padding and a near-cancellation where
        # the final multiply-add contraction is visible even for one world.
        rates[:, 0], rates[:, 1] = 0.0, 0.4
        mass[:, 0, 0], mass[:, 1, 0], mass[:, 1, 1] = -0.0, -0.0, -0.002
        m.dof_damping = wp.array(rates, dtype=wp.float32, device=self.device)
        d.qM = wp.array(mass, dtype=wp.float32, device=self.device)
        expected = wp.empty_like(d.qM)
        derivative.deriv_smooth_vel(m, d, expected)
        matches, failures = [], {}
        for mode in (0, 1):
            self.fused = mode
            try:
                self.check(m, d, expected)
            except AssertionError as error:
                failures[mode] = str(error)
            else:
                matches.append(mode)
        if len(matches) != 1:
            raise RuntimeError(f"Expected one exact contraction mode, matched {matches}, errors {failures}")
        self.fused = matches[0]
        derivative.deriv_smooth_vel(model, data, expected)
        self.check(model, data, expected)


@contextmanager
def loaded_derivative(simulation, cubin):
    model, data = simulation.wp_model, simulation.wp_data
    with wp.ScopedDevice(data.qM.device):
        candidate = CompiledDerivative(model, data, cubin)
        try:
            candidate.calibrate(model, data)
            yield candidate
        finally:
            wp.synchronize_stream()
            candidate.call("cuModuleUnload", candidate.module)


@contextmanager
def compiled_derivative(simulation, cubin):
    """Capture the stock step, replacing only the dense velocity derivative."""
    if not simulation.use_cuda_graph:
        raise ValueError("The comparison requires upstream GPU graph capture")
    model, data = simulation.wp_model, simulation.wp_data
    original = derivative.deriv_smooth_vel
    captures = 0
    with loaded_derivative(simulation, cubin) as candidate:
        def dispatch(m, d, out):
            nonlocal captures
            if m is not model or d is not data:
                return original(m, d, out)
            candidate.launch(m, d, out)
            captures += 1

        try:
            with patch.object(derivative, "deriv_smooth_vel", dispatch):
                simulation.create_graph()
                if captures != 1 or simulation.step_graph is None:
                    raise RuntimeError(f"Expected one captured derivative, saw {captures}")
                yield {"fused": bool(candidate.fused), "pitch": candidate.pitch}
        finally:
            simulation.create_graph()


def benchmark(candidate, original, model, data, expected):
    """Time an equal number of captured assemblies on the same frozen buffers."""
    calls = 128
    out = wp.empty_like(expected)
    graphs = {}
    for name, assemble in (("mujoco_warp", original), ("rumoca", candidate.launch)):
        with wp.ScopedCapture() as capture:
            for _ in range(calls):
                assemble(model, data, out)
        graphs[name] = capture.graph
        out.fill_(float("nan"))
        wp.capture_launch(capture.graph)
        require_bits(expected, out)

    samples = {name: [] for name in graphs}
    start = wp.Event(enable_timing=True)
    end = wp.Event(enable_timing=True)
    wp.synchronize_stream()
    for trial in range(8):
        for name in (tuple(graphs) if trial % 2 == 0 else tuple(reversed(graphs))):
            wp.record_event(start)
            wp.capture_launch(graphs[name])
            wp.record_event(end)
            wp.synchronize_event(end)
            samples[name].append(wp.get_event_elapsed_time(start, end) * 1000 / calls)
    return {
        "calls_per_graph": calls,
        "samples_us": samples,
        "median_us": {name: median(values) for name, values in samples.items()},
    }


def probe(env, args):
    import torch

    env.sim.use_cuda_graph = False
    env.reset()
    original = derivative.deriv_smooth_vel
    count, total = 0, args.ticks * env.cfg.decimation
    result = {"worlds": args.worlds, "control_ticks": args.ticks}
    with loaded_derivative(env.sim, args.cubin) as candidate:
        def checked(m, d, out):
            nonlocal count
            if m is not env.sim.wp_model or d is not env.sim.wp_data:
                raise RuntimeError("Unexpected simulation during the derivative probe")
            # Only the stock result continues to the stock factorization.
            original(m, d, out)
            candidate.check(m, d, out)
            count += 1
            if args.time_derivatives and count == total:
                result["derivative_assembly"] = benchmark(candidate, original, m, d, out)

        generator = torch.Generator(device="cuda:0").manual_seed(42)
        with patch.object(derivative, "deriv_smooth_vel", checked):
            for _ in range(args.ticks):
                action = torch.randn(
                    (args.worlds, env.action_manager.total_action_dim),
                    device="cuda:0", generator=generator,
                )
                env.step(action)
        if count != total or not count:
            raise RuntimeError(f"Checked {count} derivative assemblies, expected {total}")
        result.update(
            physics_substeps=count,
            compared_floats=count * args.worlds * candidate.pitch**2,
            differing_bits=0,
            fused=bool(candidate.fused),
            pitch=candidate.pitch,
        )
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("cubin", type=Path)
    parser.add_argument("--worlds", type=int, default=8)
    parser.add_argument("--ticks", type=int, default=16)
    parser.add_argument("--time-derivatives", action="store_true")
    args = parser.parse_args()
    if args.worlds < 1 or args.ticks < 1:
        parser.error("worlds and ticks must be positive")

    import torch
    from evaluate import FLAT_WALKING
    from mjlab.scripts import train

    config = train.TrainConfig.from_task(FLAT_WALKING)
    config.env.scene.num_envs = args.worlds
    config.env.seed = 42
    torch.manual_seed(42)
    env = train.ManagerBasedRlEnv(cfg=config.env, device="cuda:0")
    try:
        print(json.dumps({"task": FLAT_WALKING, **probe(env, args)}))
    finally:
        env.close()


if __name__ == "__main__":
    main()
