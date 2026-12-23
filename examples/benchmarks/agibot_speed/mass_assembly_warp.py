"""Replay SONIC 089 composite inertia and sparse mass assembly in native CUDA."""

import argparse
from contextlib import contextmanager
import ctypes as ct
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import smooth
from mujoco_warp._src.types import DeterminismType, EnableBit
import numpy as np
import warp as wp
from cuda_replay import Kernel, export_resident_operators, resident_launch_geometry
from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

SOURCE = Path(__file__).resolve().parent
FIXTURE = "Agibot089MassAssembly"
BODY_COUNT = 47
DOFS = 61
ENTRIES = 654
THREADS = 256
SM = 86


def export(args):
    signatures = (
        ("APPEND", [("real", [10]), ("real", [10])], [10]),
        ("MOMENTUM", [("real", [10]), ("real", [6])], [6]),
        ("PROJECT", [("real", [6]), ("real", [6])], []),
        ("DIAGONAL", [("real", []), ("real", [])], []),
    )
    return export_resident_operators(
        args, SOURCE / (FIXTURE + ".mo"), "agibot-089-mass-assembly",
        SOURCE / "mass_assembly_warp.cu", "RMC_MASS", signatures, SM,
    )


class MassAssemblyStage:
    def __init__(self, model, data, cubin, report):
        if (model.nbody, model.nv, model.ntendon, data.M.shape[1]) != (BODY_COUNT, DOFS, 0, ENTRIES):
            raise RuntimeError("Expected the SONIC 089 mass layout")
        if model.opt.enableflags & EnableBit.SLEEP or not model.is_sparse:
            raise RuntimeError("Expected awake sparse SONIC 089 dynamics")
        if model.dof_armature.shape != (1, DOFS) or np.any(model.jnt_actuatorid.numpy() != -1):
            raise RuntimeError("Expected shared joint armature and no actuator armature contributions")
        self.worlds = data.nworld
        self.shapes = (data.nworld, BODY_COUNT), (data.nworld, DOFS)
        self.original = smooth._crb_subtree(False), smooth._M(False)
        self.geometries = (
            resident_launch_geometry(report, self.worlds, "_crb_subtree__locals__kernel", (BODY_COUNT,), THREADS),
            resident_launch_geometry(report, self.worlds, "_M__locals__kernel", (DOFS,), THREADS),
        )
        self.kernel = Kernel(cubin, "Agibot089CompositeInertia")
        self.entries = self.kernel.function, self.kernel.entry("Agibot089SparseMass")

    def launch(self, stage, kwargs, output):
        if kwargs["dim"] != self.shapes[stage] or kwargs.get("block_dim", THREADS) != THREADS:
            raise RuntimeError("Unexpected inertia assembly launch")
        inputs = kwargs["inputs"]
        fields = (1, 2) if stage == 0 else (1, 3, 5, 10, 11, 12, 13)
        buffers = [*(inputs[index] for index in fields), output]
        if any(not array.is_contiguous for array in buffers):
            raise RuntimeError("Expected contiguous resident inertia buffers")
        arguments = [ct.c_uint64(array.ptr) for array in buffers] + [ct.c_uint(self.worlds)]
        self.kernel.launch(self.geometries[stage], arguments, self.entries[stage])

    @contextmanager
    def replace(self):
        original_launch = wp.launch
        calls = []

        def dispatch(kernel, *args, **kwargs):
            if kernel in self.original:
                index = self.original.index(kernel)
                output, = kwargs["outputs"]
                self.launch(index, kwargs, output)
                calls.append(index)
                return None
            return original_launch(kernel, *args, **kwargs)

        with patch.object(wp, "launch", dispatch):
            yield
        if calls != [0, 1]:
            raise RuntimeError("Expected one composite inertia and one packed mass launch")

    def close(self):
        wp.synchronize()
        self.kernel.close()


def verify(cubin, report, model, scene, worlds, deterministic):
    engine, data = gpu_data(model, start_state(model, scene), worlds)
    if deterministic:
        engine.opt.deterministic = DeterminismType.ALL
    stage = MassAssemblyStage(engine, data, cubin, report)
    candidate = wp.empty_like(data.crb), wp.empty_like(data.M)
    original_launch = wp.launch
    compared = [0, 0]
    calls = [0, 0]

    def dispatch(kernel, *args, **kwargs):
        if kernel not in stage.original:
            return original_launch(kernel, *args, **kwargs)
        index = stage.original.index(kernel)
        out = candidate[index]
        out.fill_(out.dtype(np.nan) if index == 0 else np.nan)
        stage.launch(index, kwargs, out)
        result = original_launch(kernel, *args, **kwargs)
        expected, = kwargs["outputs"]
        observed, wanted = out.numpy(), expected.numpy()
        np.testing.assert_array_equal(observed.view(np.uint32), wanted.view(np.uint32),
                                      err_msg=f"Mass assembly stage {index} at step {calls[index]}")
        compared[index] += observed.size
        calls[index] += 1
        return result

    try:
        rng = np.random.default_rng(157)
        with patch.object(wp, "launch", dispatch):
            for step in range(STEPS):
                if step % 4 == 0:
                    wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
                mjw.step(engine, data)
        if calls != [STEPS, STEPS]:
            raise RuntimeError("Expected both assembly launches on every physics step")
        return dict(scene=scene, worlds=worlds, deterministic=deterministic, steps=STEPS, launches=calls,
                    bit_exact_values=compared, geometry=stage.geometries,
                    resources=[stage.kernel.resources(entry) for entry in stage.entries])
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
    parser.add_argument("--scene", choices=("collision", "free"), default="collision")
    parser.add_argument("--deterministic", action="store_true")
    args = parser.parse_args()
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    check_gpu_versions()
    report = json.loads(args.deployment.read_text())
    worlds = report["worlds"] if args.worlds is None else args.worlds
    if worlds <= 0 or report["fixture"]["cuda_sm"] != SM or worlds * ENTRIES >= 2**32:
        parser.error("Expected a supported batch size and the pinned sm86 deployment")
    with wp.ScopedDevice("cuda:0"):
        cubin = args.cubin.resolve() if args.cubin else export(args)
        print(json.dumps(verify(cubin, report, load(args.xml.resolve()), args.scene, worlds, args.deterministic)),
              flush=True)


if __name__ == "__main__":
    main()
