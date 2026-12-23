"""Run SONIC 089 sparse products on the resident Warp solver buffers."""

import argparse
from collections import Counter
from contextlib import contextmanager
import ctypes as ct
import hashlib
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import solver, support
from mujoco_warp._src.types import DeterminismType
import numpy as np
import warp as wp
from warp._src import build, context

from cuda_replay import Kernel, emit_resident_operators, resident_launch_geometry
from reference import STEPS, check_gpu_versions, gpu_data, load, self_contact_state, start_state


SOURCE = Path(__file__).resolve().parent
FIXTURE = "Agibot089ResidentProducts"
MASS_ENTRY = "Agibot089ResidentMassProduct"
JACOBIAN_ENTRY = "Agibot089ResidentJacobianProduct"
MASS_WARP = "mul_m_kernel__locals___mul_m"
JACOBIAN_WARP = "_mul_jac_vec_kernel__locals__kernel"
THREADS = 256
DOFS = 61
MASS_ENTRIES = 654
GATHER_ENTRIES = 1247
ROW_CAPACITY = 448


def export(args, report):
    scalar = ("real", [])
    signatures = (
        ("DOT_TERM", [scalar, scalar, scalar], []),
        ("JACOBIAN_RESULT", [scalar, scalar, ("boolean", [])], []),
    )
    generated, operators = emit_resident_operators(
        args, SOURCE / (FIXTURE + ".mo"), "agibot-089-resident-products", "RMC_PRODUCT",
        signatures,
    )
    schedule = SOURCE / "sparse_products_warp.cu"
    source = generated / schedule.name
    source.write_text(operators + "\n" + schedule.read_text())
    cubin = source.with_suffix(".cubin")
    build.build_cuda(str(source), report["fixture"]["cuda_sm"], str(cubin),
                     pch_dir=context.runtime.get_nvrtc_pch_dir(), fuse_fp=False)
    return cubin


def addresses(buffers):
    if any(not array.is_contiguous for array in buffers):
        raise RuntimeError("Expected contiguous SONIC 089 solver buffers")
    return [ct.c_uint64(array.ptr) for array in buffers]


class ResidentProductsStage:
    def __init__(self, model, data, cubin, report):
        if not model.is_sparse or (model.nv, data.njmax, data.M.shape[1]) != (DOFS, ROW_CAPACITY, MASS_ENTRIES):
            raise RuntimeError("Expected SONIC 089 sparse product dimensions")
        if model.M_mulm_rowadr.shape != (DOFS + 1,) or model.M_mulm_entry.shape != (GATHER_ENTRIES,):
            raise RuntimeError("Unexpected SONIC 089 mass gather table")
        self.worlds = data.nworld
        row_offsets = model.M_mulm_rowadr.numpy()
        gather = model.M_mulm_entry.numpy()
        if row_offsets[0] != 0 or row_offsets[-1] != GATHER_ENTRIES or np.any(np.diff(row_offsets) < 0):
            raise RuntimeError("Invalid SONIC 089 mass row offsets")
        if np.any((gather >> 32) >= MASS_ENTRIES) or np.any((gather & 0xFFFFFFFF) >= DOFS):
            raise RuntimeError("Invalid SONIC 089 packed mass or coordinate index")
        # Keep the exported buffer ABI compatible with earlier cubins.
        self.offset = wp.array(row_offsets.astype(np.int64), dtype=wp.int64)
        self.gather = wp.array(gather.view(np.int64), dtype=wp.int64)
        self.mass_ops = {support.mul_m_kernel(flag): flag for flag in (False, True)}
        deterministic = bool(model.opt.deterministic & DeterminismType.ATOMICS)
        self.jacobian_ops = {solver._mul_jac_vec_kernel(True, DOFS, DOFS, False, flag, deterministic): flag
                             for flag in (False, True)}
        self.mass_grid = resident_launch_geometry(report, self.worlds, MASS_WARP, (DOFS,), THREADS)
        self.jacobian_grid = resident_launch_geometry(report, self.worlds, JACOBIAN_WARP, (ROW_CAPACITY,), THREADS)
        self.kernel = Kernel(cubin, MASS_ENTRY)
        self.jacobian_entry = self.kernel.entry(JACOBIAN_ENTRY)

    def launch_mass(self, check_skip, kwargs, output):
        if kwargs["dim"] != (self.worlds, DOFS) or kwargs.get("block_dim", THREADS) != THREADS:
            raise RuntimeError("Unexpected Warp mass product launch")
        _, _, mass, vector, skip = kwargs["inputs"]
        args = addresses((self.offset, self.gather, mass, vector))
        args += [ct.c_uint64(skip.ptr if check_skip else 0), *addresses((output,)), ct.c_uint(self.worlds)]
        self.kernel.launch(self.mass_grid, args)

    def launch_jacobian(self, subtract, kwargs, output):
        active, count, start, column, matrix, reference, _, capacity, vector, skip, stride = kwargs["inputs"]
        if (capacity != ROW_CAPACITY or stride != ROW_CAPACITY
                or kwargs["dim"] != (self.worlds, stride, 1) or kwargs.get("block_dim", THREADS) != THREADS):
            raise RuntimeError("Unexpected Warp Jacobian product launch")
        args = addresses((active, count, start, column, matrix, reference, vector, skip, output))
        args += [ct.c_uint(self.worlds), ct.c_int(capacity), ct.c_int(stride), ct.c_int(matrix.shape[2]),
                 ct.c_bool(subtract)]
        self.kernel.launch(self.jacobian_grid, args, self.jacobian_entry)

    @contextmanager
    def replace(self):
        original = wp.launch
        calls = Counter()

        def dispatch(operation, *args, **kwargs):
            if operation in self.mass_ops:
                output, = kwargs["outputs"]
                self.launch_mass(self.mass_ops[operation], kwargs, output)
                calls["mass"] += 1
                return None
            if operation in self.jacobian_ops:
                output, = kwargs["outputs"]
                self.launch_jacobian(self.jacobian_ops[operation], kwargs, output)
                calls["jacobian"] += 1
                return None
            return original(operation, *args, **kwargs)

        with patch.object(wp, "launch", dispatch):
            yield
        if not calls["mass"] or not calls["jacobian"]:
            raise RuntimeError(f"Missing expected solver product launches: {dict(calls)}")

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
    stage = ResidentProductsStage(engine, data, cubin, report)
    scratch = {}
    compared = Counter()
    active_values = Counter()
    launches = Counter()
    original = wp.launch

    def dispatch(operation, *parameters, **kwargs):
        if operation in stage.mass_ops:
            name, launch, flag = "mass", stage.launch_mass, stage.mass_ops[operation]
        elif operation in stage.jacobian_ops:
            flag = stage.jacobian_ops[operation]
            name = "jacobian_minus_aref" if flag else "jacobian"
            launch = stage.launch_jacobian
        else:
            return original(operation, *parameters, **kwargs)
        stock, = kwargs["outputs"]
        if name not in scratch:
            scratch[name] = wp.empty_like(stock)
        candidate = scratch[name]
        wp.copy(candidate, stock)
        launch(flag, kwargs, candidate)
        result = original(operation, *parameters, **kwargs)
        actual, expected = candidate.numpy(), stock.numpy()
        np.testing.assert_array_equal(actual.view(np.uint32), expected.view(np.uint32),
                                      err_msg=f"{name} after product launch {launches[name] + 1}")
        compared[name] += actual.size
        if name == "mass":
            active_values[name] += DOFS * int((~kwargs["inputs"][4].numpy()).sum()) if flag else actual.size
        else:
            nefc = np.minimum(kwargs["inputs"][0].numpy(), ROW_CAPACITY)
            active_values[name] += int(nefc[~kwargs["inputs"][9].numpy()].sum())
        launches[name] += 1
        return result

    try:
        rng = np.random.default_rng(157)
        with patch.object(wp, "launch", dispatch):
            for step in range(STEPS):
                if step % 4 == 0:
                    wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
                mjw.step(engine, data)
        if set(launches) != {"mass", "jacobian", "jacobian_minus_aref"}:
            raise RuntimeError(f"Missing expected product replays: {dict(launches)}")
        reference = {name: resources for module in report["warp_modules"]
                     for name, resources in module["driver_resources"].items()
                     if name.startswith((MASS_WARP + "_", JACOBIAN_WARP + "_"))}
        candidate = dict(mass=stage.kernel.resources(), jacobian=stage.kernel.resources(stage.jacobian_entry))
        print(json.dumps(dict(worlds=worlds, steps=STEPS, bit_exact_values=compared, active_values=active_values,
                              launches=launches, mass_geometry=stage.mass_grid, jacobian_geometry=stage.jacobian_grid,
                              resources=dict(reference=reference, candidate=candidate))), flush=True)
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
