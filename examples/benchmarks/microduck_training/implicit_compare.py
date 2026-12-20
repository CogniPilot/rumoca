"""Reference-harness bridge for a compiled Modelica implicit integration solve."""

import argparse
from contextlib import contextmanager
import ctypes as c
from functools import partial
import json
import os
from pathlib import Path
from statistics import median
from unittest.mock import patch

import numpy as np
import warp as wp
from mujoco_warp._src import derivative, forward, smooth
from mujoco_warp._src.types import IntegratorType, TrnType


class CompiledImplicitSolve:
    def __init__(self, cubin, model, data):
        if model.nv != 21 or model.is_sparse or model.ntendon or model.nflex:
            raise ValueError("The compiled solve expects the pinned dense 21-coordinate MicroDuck tree")
        if model.opt.integrator != IntegratorType.IMPLICITFAST or model.opt.disableflags:
            raise ValueError("The reference task must use its default implicit-fast dynamics")
        if not np.isin(model.actuator_trntype.numpy(), [TrnType.JOINT, TrnType.JOINTINPARENT]).all():
            raise ValueError("Only direct-joint transmissions preserve the checked derivative inertia pattern")
        if data.qM.shape[1] != data.qM.shape[2] or data.qM.shape[1] < model.nv:
            raise ValueError("The dense integration matrix must have a square world-strided layout")
        self.worlds = data.nworld
        self.pitch = data.qM.shape[1]
        self.driver = c.CDLL("libcuda.so.1")
        self.module = c.c_void_p()
        self.kernel = c.c_void_p()
        self.call("cuModuleLoad", c.byref(self.module), os.fsencode(cubin))
        self.call("cuModuleGetFunction", c.byref(self.kernel), self.module, b"pollen_implicit_solve")
        (worlds_per_block,) = self.layout("worlds_per_block")
        if worlds_per_block != 32:
            raise ValueError("The compiled solve requires 32 independent worlds per block")
        self.blocks = (self.worlds + worlds_per_block - 1) // worlds_per_block
        parents = model.dof_parentid.numpy()
        pairs = []
        for row in range(model.nv):
            ancestry = [row]
            while parents[ancestry[-1]] >= 0:
                ancestry.append(int(parents[ancestry[-1]]))
            pairs.extend((row, column) for column in reversed(ancestry))
        if list(zip(self.layout("rows"), self.layout("columns"), strict=True)) != pairs:
            raise ValueError("The Warp joint ancestry and emitted Solve layout differ")
        self.matrix = wp.empty(data.qM.shape, dtype=wp.float32, device=data.qM.device)
        self.output = wp.empty(data.qvel.shape, dtype=wp.float32, device=data.qvel.device)

    def call(self, name, *args):
        status = getattr(self.driver, name)(*args)
        if status:
            description = c.c_char_p()
            self.driver.cuGetErrorString(status, c.byref(description))
            raise RuntimeError(f"{name}: {description.value!r}")

    def layout(self, name):
        address = c.c_uint64()
        size = c.c_size_t()
        self.call("cuModuleGetGlobal_v2", c.byref(address), c.byref(size), self.module, f"pollen_layout_{name}".encode())
        table = (c.c_uint32 * (size.value // c.sizeof(c.c_uint32)))()
        self.call("cuMemcpyDtoH_v2", table, address, size)
        return table

    def solve(self, effort):
        if not effort.is_contiguous or effort.shape != self.output.shape or effort.dtype != wp.float32:
            raise ValueError("The reference constrained force must be a contiguous Float32 array")
        values = (
            c.c_uint64(self.matrix.ptr), c.c_uint64(effort.ptr), c.c_uint64(self.output.ptr),
            c.c_int(self.worlds), c.c_int(self.pitch),
        )
        arguments = (c.c_void_p * len(values))(*(c.addressof(value) for value in values))
        self.call(
            "cuLaunchKernel", self.kernel, self.blocks, 1, 1, 32, 1, 1, 0,
            c.c_void_p(wp.get_stream().cuda_stream), arguments, None,
        )

    def reference(self, model, data):
        reference = wp.empty_like(self.output)
        factor = wp.empty_like(self.matrix)
        diagonal = wp.empty_like(self.output)
        solve = partial(
            smooth.factor_solve_i, model, data, self.matrix, factor, diagonal, reference, data.efc.Ma
        )
        return solve, reference

    def check(self, model, data):
        derivative.deriv_smooth_vel(model, data, self.matrix)
        solve_reference, reference = self.reference(model, data)
        solve_reference()
        self.solve(data.efc.Ma)
        expected, actual = reference.numpy(), self.output.numpy()
        np.testing.assert_allclose(actual, expected, rtol=3e-4, atol=2e-3)
        return float(np.max(np.abs(actual - expected)))

    def benchmark(self, model, data):
        calls_per_graph = 128
        derivative.deriv_smooth_vel(model, data, self.matrix)
        solve_reference, _ = self.reference(model, data)
        solve_candidate = partial(self.solve, data.efc.Ma)
        graphs = {}
        for name, solve in (("mujoco_warp", solve_reference), ("rumoca", solve_candidate)):
            with wp.ScopedCapture() as capture:
                for _ in range(calls_per_graph):
                    solve()
            graphs[name] = capture.graph
            wp.capture_launch(capture.graph)
        wp.synchronize_stream()
        samples = {name: [] for name in graphs}
        start = wp.Event(enable_timing=True)
        end = wp.Event(enable_timing=True)
        for trial in range(8):
            order = tuple(graphs) if trial % 2 == 0 else tuple(reversed(graphs))
            for name in order:
                wp.record_event(start)
                wp.capture_launch(graphs[name])
                wp.record_event(end)
                elapsed = wp.get_event_elapsed_time(start, end)
                samples[name].append(elapsed * 1000 / calls_per_graph)
        return {"samples_us": samples, "median_us": {name: median(values) for name, values in samples.items()}}

    def step(self, model, data):
        derivative.deriv_smooth_vel(model, data, self.matrix)
        self.solve(data.efc.Ma)
        forward._advance(model, data, self.output)


@contextmanager
def compiled_integration(simulation, cubin):
    """Replace only the integration solve in the comparison runner's graph."""
    if not simulation.use_cuda_graph:
        raise ValueError("The controlled GPU comparison requires the upstream CUDA graph path")
    model, data = simulation.wp_model, simulation.wp_data
    with wp.ScopedDevice(data.qM.device):
        solver = CompiledImplicitSolve(cubin, model, data)
    original = forward.implicit

    def dispatch(m, d):
        if m is model and d is data:
            solver.step(m, d)
        else:
            original(m, d)

    try:
        with patch.object(forward, "implicit", dispatch):
            simulation.create_graph()
            yield
    finally:
        simulation.create_graph()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("cubin", type=Path)
    parser.add_argument("--worlds", type=int, default=8)
    parser.add_argument("--ticks", type=int, default=16)
    parser.add_argument("--time-solves", action="store_true", help="time factorization and substitution on the same inputs")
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
        model, data = env.sim.wp_model, env.sim.wp_data
        with wp.ScopedDevice(data.qM.device):
            candidate = CompiledImplicitSolve(args.cubin.resolve(), model, data)
            original = forward.implicit
            errors = []

            def checked_implicit(m, d):
                if m is not model or d is not data:
                    raise RuntimeError("The parity probe received an unexpected simulation")
                errors.append(candidate.check(m, d))
                original(m, d)

            # Evaluate the candidate on the exact matrices seen by the stock
            # integrator, then advance with the stock result for this probe.
            env.sim.use_cuda_graph = False
            env.reset()
            generator = torch.Generator(device="cuda:0").manual_seed(42)
            with patch.object(forward, "implicit", checked_implicit):
                for _ in range(args.ticks):
                    action = torch.randn(
                        (args.worlds, env.action_manager.total_action_dim),
                        device="cuda:0", generator=generator,
                    )
                    env.step(action)
            timing = candidate.benchmark(model, data) if args.time_solves else None
        if len(errors) != args.ticks * env.cfg.decimation:
            raise RuntimeError(f"Expected one Newton system per substep, checked {len(errors)}")
        result = {
            "task": FLAT_WALKING, "worlds": args.worlds, "control_ticks": args.ticks,
            "physics_substeps": len(errors), "max_absolute_acceleration_error": max(errors),
        }
        if timing is not None:
            result["factor_and_solve"] = timing
        print(json.dumps(result))
    finally:
        env.close()


if __name__ == "__main__":
    main()
