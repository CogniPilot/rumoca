"""Run the four SONIC 089 center-of-mass operators on live CUDA buffers."""

import argparse
from contextlib import contextmanager
import ctypes as ct
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import smooth
from mujoco_warp._src.types import DeterminismType
import numpy as np
import warp as wp

from cuda_replay import Kernel, export_resident_operators, resident_launch_geometry
from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

SOURCE = Path(__file__).resolve().parent
THREADS = 256
SM = 86
BODY_COUNT = 47
JOINT_COUNT = 44
DOFS = 61
OPERATORS = (
    ("_subtree_com", "Agibot089SubtreeCenters", (BODY_COUNT,), (0, 1, 2, 3)),
    ("_subtree_com_world", "Agibot089WorldCenter", (), (1, 2, 3, 4, 5)),
    ("_cinert", "Agibot089BodyInertias", (BODY_COUNT,), (0, 1, 2, 3, 4, 5)),
    ("_cdof", "Agibot089MotionAxes", (JOINT_COUNT,), (0, 1, 2, 3, 4, 5, 6, 7)),
)
FRAME_STRIDES = ({3: 2}, {3: 1}, {3: 2, 4: 2}, {})


def export(args):
    scalar = ("real", [])
    vector = ("real", [3])
    quat = ("real", [4])
    signatures = (
        ("SEED", [vector, scalar], [3]),
        ("MOMENT", [scalar, vector, vector], [3]),
        ("CENTER", [vector, scalar, vector], [3]),
        ("INERTIA", [vector, quat, scalar, vector, vector], [10]),
        ("ROTATE", [quat, vector, vector], [3, 6]),
        ("HINGE", [vector, vector, vector], [6]),
    )
    return export_resident_operators(
        args, SOURCE / "Agibot089CenterOfMass.mo", "agibot-089-center-of-mass",
        SOURCE / "center_of_mass_warp.cu", "RMC_COM", signatures, SM,
    )


class CenterOfMassStage:
    def __init__(self, model, data, cubin, report):
        if (model.nbody, model.njnt, model.nv) != (BODY_COUNT, JOINT_COUNT, DOFS):
            raise RuntimeError("Expected the SONIC 089 center-of-mass layout")
        if any(array.shape != (1, BODY_COUNT) for array in
               (model.body_mass, model.body_subtreemass, model.body_inertia)):
            raise RuntimeError("Expected a shared mass and inertia table")
        if model.body_tree[1].shape[0] > smooth.WORLD_SUM_BLOCK:
            raise RuntimeError("Expected Warp's scalar-per-world root accumulation")
        self.worlds = data.nworld
        self.original = tuple(getattr(smooth, field) for field, _, _, _ in OPERATORS)
        self.geometries = tuple(resident_launch_geometry(report, self.worlds, field, shape, THREADS)
                                for field, _, shape, _ in OPERATORS)
        self.kernel = Kernel(cubin, OPERATORS[0][1])
        self.entries = (self.kernel.function, *(self.kernel.entry(symbol) for _, symbol, _, _ in OPERATORS[1:]))

    def launch(self, index, kwargs, output):
        _, _, shape, slots = OPERATORS[index]
        dim = kwargs["dim"]
        if isinstance(dim, int):
            dim = (dim,)
        if tuple(dim) != (self.worlds, *shape) or kwargs.get("block_dim", THREADS) != THREADS:
            raise RuntimeError("Unexpected center-of-mass launch")
        inputs = kwargs["inputs"]
        buffers = [*(inputs[slot] for slot in slots), output]
        views = FRAME_STRIDES[index]
        if any(not array.is_contiguous for slot, array in enumerate(buffers) if slot not in views):
            raise RuntimeError("Expected contiguous resident center-of-mass buffers")
        strides = [stride for slot, ndim in views.items() for stride in buffers[slot].strides[:ndim]]
        if any(stride <= 0 or stride % ct.sizeof(ct.c_float) for stride in strides):
            raise RuntimeError("Expected aligned positive spatial frame strides")
        arguments = [ct.c_uint64(array.ptr) for array in buffers]
        arguments += [ct.c_size_t(stride // ct.sizeof(ct.c_float)) for stride in strides]
        arguments.append(ct.c_uint(self.worlds))
        self.kernel.launch(self.geometries[index], arguments, self.entries[index])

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
        if calls != list(range(len(OPERATORS))):
            raise RuntimeError("Expected each center-of-mass stage once and in reference order")

    def close(self):
        wp.synchronize()
        self.kernel.close()


def verify(cubin, report, model, scene, worlds, deterministic):
    engine, data = gpu_data(model, start_state(model, scene), worlds)
    if deterministic:
        engine.opt.deterministic = DeterminismType.ALL
    stage = CenterOfMassStage(engine, data, cubin, report)
    scratch = [wp.empty_like(array) for array in (data.subtree_com, data.subtree_com, data.cinert, data.cdof)]
    original_launch = wp.launch
    compared = [0] * len(OPERATORS)
    values_per_world = (3 * (BODY_COUNT - 1), 3, 10 * BODY_COUNT, 6 * DOFS)
    calls = [0] * len(OPERATORS)

    def dispatch(kernel, *args, **kwargs):
        if kernel not in stage.original:
            return original_launch(kernel, *args, **kwargs)
        index = stage.original.index(kernel)
        expected, = kwargs["outputs"]
        candidate = scratch[index]
        wp.copy(candidate, expected)
        stage.launch(index, kwargs, candidate)
        result = original_launch(kernel, *args, **kwargs)
        actual, wanted = candidate.numpy(), expected.numpy()
        np.testing.assert_array_equal(actual.view(np.uint32), wanted.view(np.uint32),
                                      err_msg=f"Center-of-mass stage {index}, launch {calls[index]}")
        compared[index] += worlds * values_per_world[index]
        calls[index] += 1
        return result

    try:
        rng = np.random.default_rng(157)
        with patch.object(wp, "launch", dispatch):
            for step in range(STEPS):
                if step % 4 == 0:
                    wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
                mjw.step(engine, data)
        if calls != [STEPS] * len(OPERATORS):
            raise RuntimeError("Expected every center-of-mass launch on each physics step")
        return dict(scene=scene, worlds=worlds, deterministic=deterministic, steps=STEPS,
                    launches=calls, bit_exact_values=compared, geometry=stage.geometries,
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
    if worlds <= 0 or report["fixture"]["cuda_sm"] != SM or worlds * BODY_COUNT * 10 >= 2**32:
        parser.error("Expected a supported batch size and pinned sm86 deployment")
    with wp.ScopedDevice("cuda:0"):
        cubin = args.cubin.resolve() if args.cubin else export(args)
        print(json.dumps(verify(cubin, report, load(args.xml.resolve()), args.scene, worlds, args.deterministic)),
              flush=True)


if __name__ == "__main__":
    main()
