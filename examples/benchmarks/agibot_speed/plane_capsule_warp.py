"""Run the generated plane-capsule geometry inside the live primitive launch."""

import argparse
from contextlib import contextmanager
import hashlib
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import collision_driver, collision_primitive
from mujoco_warp._src.collision_core import Geom, write_contact
from mujoco_warp._src.types import DeterminismType, GeomType, vec5
import numpy as np
import warp as wp

from cuda_replay import emit_resident_operators
from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

SOURCE = Path(__file__).resolve().parent
BLOCK = 256
PLANE_CAPSULE = GeomType.PLANE, GeomType.CAPSULE
Vec17 = wp.types.vector(length=17, dtype=wp.float32)


def emit_preamble(args):
    signatures = (("GEOMETRY", [("real", [3])] * 4 + [("real", [])] * 2, [17]),)
    generated, code = emit_resident_operators(
        args, SOURCE / "Agibot089PlaneCapsule.mo", "agibot-089-plane-capsule", "RMC_CAPSULE", signatures,
    )
    preamble = generated / "plane_capsule.cuh"
    preamble.write_text(code + "\n")
    return preamble


@wp.func_native(r"""
    const void* inputs[] = {normal.c, plane_position.c, capsule_position.c, axis.c, &radius, &half_length};
    wp::vec_t<17, float> contact;
    void* outputs[] = {contact.c};
    if (RMC_CAPSULE_GEOMETRY(inputs, outputs, nullptr RMC_TYPED_SAME)) { asm volatile("trap;"); }
    return contact;
""")
def generated_geometry(
    normal: wp.vec3, plane_position: wp.vec3, capsule_position: wp.vec3, axis: wp.vec3,
    radius: float, half_length: float,
) -> Vec17:
    """Evaluate two contact points and the common frame."""


# Contact publication follows MuJoCo Warp 4.1.0 collision_primitive.py.
# Copyright 2025 The Newton Developers. SPDX-License-Identifier: Apache-2.0
@wp.func
def generated_plane_capsule(
    capacity: int, plane: Geom, capsule: Geom, world: int, margin: float, gap: float, dimension: int,
    friction: vec5, solref: wp.vec2, friction_ref: wp.vec2, solimp: vec5, adhesion: float,
    geoms: wp.vec2i, pairid: wp.vec2i,
    distance_out: wp.array[float], position_out: wp.array[wp.vec3], frame_out: wp.array[wp.mat33],
    margin_out: wp.array[float], friction_out: wp.array[vec5], solref_out: wp.array[wp.vec2],
    friction_ref_out: wp.array[wp.vec2], solimp_out: wp.array[vec5], dimension_out: wp.array[int],
    geom_out: wp.array[wp.vec2i], address_out: wp.array2d[int], world_out: wp.array[int],
    type_out: wp.array[int], id_out: wp.array[int], adhesion_out: wp.array[float], count_out: wp.array[int],
):
    axis = wp.vec3(capsule.rot[0, 2], capsule.rot[1, 2], capsule.rot[2, 2])
    samples = generated_geometry(plane.normal, plane.pos, capsule.pos, axis, capsule.size[0], capsule.size[1])
    frame = wp.mat33(samples[8], samples[9], samples[10], samples[11], samples[12], samples[13],
                     samples[14], samples[15], samples[16])
    for endpoint in range(2):
        index = endpoint * 4
        position = wp.vec3(samples[index + 1], samples[index + 2], samples[index + 3])
        write_contact(capacity, endpoint, samples[index], position, frame, margin, gap, dimension, friction,
                      solref, friction_ref, solimp, adhesion, geoms, pairid, world, distance_out, position_out,
                      frame_out, margin_out, friction_out, solref_out, friction_ref_out, solimp_out, dimension_out,
                      geom_out, address_out, world_out, type_out, id_out, adhesion_out, count_out)


def primitive_types(model):
    _, selected = collision_driver._collision_table_pairs(model)
    types = []
    functions = []
    for pair, function in collision_primitive._PRIMITIVE_COLLISIONS.items():
        if pair not in selected:
            continue
        index = collision_primitive.upper_trid_index(len(GeomType), pair[0].value, pair[1].value)
        if model.geom_pair_type_count[index]:
            types.append(pair)
            functions.append(function)
    return types, functions


class PlaneCapsuleStage:
    def __init__(self, model, data, preamble, report):
        types, functions = primitive_types(model)
        if (GeomType.PLANE, GeomType.CAPSULE) not in types or model.ngeom != 66:
            raise RuntimeError("Expected the pinned SONIC 089 primitive dispatch")
        reference, = [node for node in report["kernel_launches"] if node["kernel"].startswith("_primitive_narrowphase__")]
        self.capacity = data.naconmax
        self.grid = (self.capacity + BLOCK - 1) // BLOCK
        if reference["blockX"] != BLOCK or reference["dynamicSharedMemory"]:
            raise RuntimeError("Unexpected Warp primitive block geometry")
        if data.nworld == report["worlds"] and reference["gridX"] != self.grid:
            raise RuntimeError("Unexpected Warp primitive grid")
        self.original = collision_primitive._primitive_narrowphase(types, functions)
        functions[types.index(PLANE_CAPSULE)] = generated_plane_capsule
        self.generated = collision_primitive._primitive_narrowphase(types, functions)
        options = wp.ModuleBuildOptions(extra_cuda_preamble=preamble.read_text())
        wp.set_module_options({"extra_build_options": options}, module=self.generated.module)
        self.device = data.qpos.device
        wp.load_module(module=self.generated.module, device=self.device, block_dim=BLOCK)

    def validate(self, kwargs):
        if kwargs["dim"] != self.capacity or kwargs.get("block_dim", BLOCK) != BLOCK:
            raise RuntimeError("Unexpected Warp primitive launch")

    @contextmanager
    def replace(self):
        original_launch = wp.launch
        calls = 0

        def dispatch(kernel, *args, **kwargs):
            nonlocal calls
            if kernel is not self.original:
                return original_launch(kernel, *args, **kwargs)
            self.validate(kwargs)
            calls += 1
            return original_launch(self.generated, *args, **kwargs)

        with patch.object(wp, "launch", dispatch):
            yield
        if calls != 1:
            raise RuntimeError("Expected one primitive narrowphase launch")


def contact_fields(outputs, start, end):
    fields = [array.numpy()[start:end] for array in outputs[:-1]]
    geom, world, endpoint = fields[9], fields[11], fields[13]
    order = np.lexsort((endpoint, geom[:, 1], geom[:, 0], world))
    return [field[order] for field in fields]


def verify(preamble, report, model, worlds, deterministic):
    engine, data = gpu_data(model, start_state(model, "collision"), worlds)
    if deterministic:
        engine.opt.deterministic = DeterminismType.ALL
    stage = PlaneCapsuleStage(engine, data, preamble, report)
    geom_types = engine.geom_type.numpy()
    original_launch = wp.launch
    scratch = None
    launches = 0
    compared = 0
    plane_capsule_records = 0
    rng = np.random.default_rng(157)

    def dispatch(kernel, *args, **kwargs):
        nonlocal scratch, launches, compared, plane_capsule_records
        if kernel is not stage.original:
            return original_launch(kernel, *args, **kwargs)
        stage.validate(kwargs)
        expected = kwargs["outputs"]
        if scratch is None:
            scratch = [wp.empty_like(array) for array in expected]
        before = int(expected[-1].numpy()[0])
        wp.copy(scratch[-1], expected[-1])
        original_launch(stage.generated, *args, **dict(kwargs, outputs=scratch))
        result = original_launch(kernel, *args, **kwargs)
        end = int(expected[-1].numpy()[0])
        np.testing.assert_array_equal(scratch[-1].numpy(), [end])
        if end > data.naconmax:
            raise RuntimeError("The replay requires the primitive contacts to fit in the live buffer")
        actual, reference = contact_fields(scratch, before, end), contact_fields(expected, before, end)
        for field, (out, ref) in enumerate(zip(actual, reference)):
            np.testing.assert_array_equal(out.view(np.uint32), ref.view(np.uint32),
                                          err_msg=f"Primitive field {field}, launch {launches}")
        geoms = reference[9]
        kinds = geom_types[geoms]
        plane_capsule_records += int(np.count_nonzero(np.all(kinds == PLANE_CAPSULE, axis=1)))
        compared += end - before
        launches += 1
        return result

    with patch.object(wp, "launch", dispatch):
        for step in range(STEPS):
            if step % 4 == 0:
                wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
            mjw.step(engine, data)
    if launches != STEPS or not plane_capsule_records:
        raise RuntimeError("The driven rollout must exercise the plane-capsule operator on the primitive schedule")
    resources = {name: wp.get_cuda_kernel_properties(kernel, device=stage.device, block_dim=BLOCK)
                 for name, kernel in (("generated", stage.generated), ("reference", stage.original))}
    return dict(worlds=worlds, deterministic=deterministic, launches=launches, matching_records=compared,
                plane_capsule_records=plane_capsule_records, grid=stage.grid, threads=BLOCK, resources=resources)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("deployment", type=Path)
    parser.add_argument("xml", type=Path)
    parser.add_argument("--preamble", type=Path)
    parser.add_argument("--worlds", type=int)
    parser.add_argument("--deterministic", action="store_true")
    args = parser.parse_args()
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    check_gpu_versions()
    report = json.loads(args.deployment.read_text())
    worlds = report["worlds"] if args.worlds is None else args.worlds
    if (worlds < 1 or report["scene"] != "collision" or report["fixture"]["cuda_sm"] != 86
            or hashlib.sha256(args.xml.read_bytes()).hexdigest() != report["model_sha256"]):
        parser.error("Expected the pinned sm86 collision deployment")
    with wp.ScopedDevice("cuda:0"):
        preamble = args.preamble if args.preamble is not None else emit_preamble(args)
        print(json.dumps(verify(preamble, report, load(args.xml.resolve()), worlds, args.deterministic)), flush=True)


if __name__ == "__main__":
    main()
