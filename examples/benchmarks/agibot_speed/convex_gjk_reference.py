# SPDX-License-Identifier: Apache-2.0
# Capture adapter for MuJoCo Warp 4.1.0, collision_convex.py and collision_gjk.py.
# Copyright 2025 The Newton Developers.
# Copyright 2026 CogniPilot Foundation.
"""Archive pinned GJK and EPA outputs for the standalone Rumoca CUDA verifier."""

from argparse import ArgumentParser
from pathlib import Path

import numpy as np
import warp as wp
import mujoco_warp as mjw
from mujoco_warp._src.collision_core import geom_collision_pair_from_types
from mujoco_warp._src.collision_gjk import GJKResult, gjk_phase, epa_phase, _get_face_verts, _gjk_simplex_to_epa
from reference import STEPS, check_gpu_versions, load


def capture_kernel(first: int, second: int, expand: bool):
    @wp.kernel(module="unique", enable_backward=False)
    def capture(
        count: wp.array[int], queue: wp.array2d[wp.vec4i],
        position: wp.array2d[wp.vec3], orientation: wp.array2d[wp.quat],
        geom_type: wp.array[int], dataid: wp.array2d[int], size: wp.array2d[wp.vec3],
        margin: wp.array2d[float], gap: wp.array2d[float], tolerance: wp.array[float],
        vertadr: wp.array[int], vertnum: wp.array[int], graphadr: wp.array[int],
        vert: wp.array[wp.vec3], graph: wp.array[int], polynum: wp.array[int],
        polyadr: wp.array[int], polynormal: wp.array[wp.vec3], polyvertadr: wp.array[int],
        polyvertnum: wp.array[int], polyvert: wp.array[int], polymapadr: wp.array[int],
        polymapnum: wp.array[int], polymap: wp.array[int],
        points: wp.array2d[wp.vec3], indices: wp.array2d[int], faces: wp.array2d[int],
        pr: wp.array2d[wp.vec3], norm2: wp.array2d[float], edges: wp.array2d[int],
        overflow: wp.array[int], seeds: wp.array[GJKResult], out: wp.array3d[float], epa: wp.array3d[float],
    ):
        world, slot = wp.tid()
        if slot >= count[world]:
            return
        pair = queue[world, slot]
        g1, g2 = pair[0], pair[1]
        if geom_type[g1] != first or geom_type[g2] != second:
            return
        left, right = geom_collision_pair_from_types(
            dataid, size, vertadr, vertnum, graphadr, vert, graph, polynum, polyadr, polynormal,
            polyvertadr, polyvertnum, polyvert, polymapadr, polymapnum, polymap,
            position, orientation, first, second, wp.vec2i(g1, g2), world)
        left.margin = margin[0, g1] + margin[0, g2]
        right.margin = left.margin
        right.pos = right.pos - left.pos
        left.pos = wp.vec3(0.0)
        row = world * 96 + slot
        # Keep GJK and EPA in separate oracle kernels. Inlining EPA changes the
        # compiler's multiply-add contractions inside the GJK witness calculation.
        if wp.static(not expand):
            needs_epa, distance, contacts, w1, w2, seed, a, b = gjk_phase(
                tolerance[0], gap[0, g1] + gap[0, g2], 35, left, right, first, second, left.pos, right.pos)
            out[world, slot, 0] = float(needs_epa)
            out[world, slot, 1] = distance
            for axis in range(3):
                out[world, slot, 2+axis] = w1[axis]
                out[world, slot, 5+axis] = w2[axis]
                out[world, slot, 11+axis] = seed.x1[axis]
                out[world, slot, 14+axis] = seed.x2[axis]
            out[world, slot, 8] = float(a.index)
            out[world, slot, 9] = float(b.index)
            out[world, slot, 10] = seed.dist
            out[world, slot, 17] = float(seed.dim)
            out[world, slot, 18] = float(seed.separated)
            out[world, slot, 19] = float(seed.index1)
            out[world, slot, 20] = float(seed.index2)
            for vertex in range(4):
                out[world, slot, 21+vertex] = float(seed.simplex_index1[vertex])
                out[world, slot, 25+vertex] = float(seed.simplex_index2[vertex])
                for axis in range(3):
                    out[world, slot, 29+3*vertex+axis] = seed.simplex[vertex, axis]
                    out[world, slot, 41+3*vertex+axis] = seed.simplex1[vertex, axis]
                    out[world, slot, 53+3*vertex+axis] = seed.simplex2[vertex, axis]
            seeds[row] = seed
            return
        seed = seeds[row]
        needs_epa = bool(out[world, slot, 0])
        distance = out[world, slot, 1]
        contacts = int(1)
        w1 = wp.vec3(out[world, slot, 2], out[world, slot, 3], out[world, slot, 4])
        w2 = wp.vec3(out[world, slot, 5], out[world, slot, 6], out[world, slot, 7])
        left.index = int(out[world, slot, 8])
        right.index = int(out[world, slot, 9])
        face = int(-1)
        if needs_epa:
            distance, contacts, w1, w2, face = epa_phase(
                tolerance[0], 35, seed, left, right, first, second, points[row], indices[row], faces[row],
                pr[row], norm2[row], edges[row], False, world, overflow)
        elif first != 2 and distance < left.margin and seed.dim > 0:
            face = _gjk_simplex_to_epa(seed, points[row], indices[row], faces[row])
        epa[world, slot, 0] = distance
        epa[world, slot, 7] = float(face)
        epa[world, slot, 8] = float(contacts)
        for axis in range(3):
            epa[world, slot, 1+axis] = w1[axis]
            epa[world, slot, 4+axis] = w2[axis]
        if face >= 0:
            verts = _get_face_verts(faces[row, face])
            for i in range(3):
                j = verts[i]*2
                epa[world, slot, 9+8*i] = float(indices[row, j])
                epa[world, slot, 10+8*i] = float(indices[row, j+1])
                for axis in range(3):
                    epa[world, slot, 11+8*i+axis] = points[row, j][axis]
                    epa[world, slot, 14+8*i+axis] = points[row, j+1][axis]
    return capture


def box_probes(cpu, model):
    """Ask stock Warp for directed contacts missing from the walking capture."""
    from convex_support_warp import box_face_poses, center_in_geom, probe_poses
    from mujoco_warp._src.collision_driver import _collision_table_pairs, prepare_collision_context
    from mujoco_warp._src.collision_convex import convex_narrowphase

    data = mjw.make_data(cpu, nworld=STEPS, nconmax=96, njmax=448)
    ctx = prepare_collision_context(model, data)
    kinds = model.geom_type.numpy()
    a, b = np.flatnonzero(kinds == 6)[:2]
    mesh = np.flatnonzero(kinds == 7)[0]
    half = STEPS // 2
    coords = np.zeros((STEPS, model.ngeom, 3), dtype=np.float32)
    quats = np.zeros((STEPS, model.ngeom, 4), dtype=np.float32)
    quats[..., 0] = 1
    box_face_poses(coords, quats, a, b, model.geom_size.numpy()[0], half)
    for geom, axis in ((a, (1, 2, -1)), (mesh, (-1, 1, 2))):
        center = center_in_geom(model, geom, kinds[geom])
        coords[half:, geom], quats[half:, geom] = probe_poses(half, center, axis)
    coords[half:, mesh, 0] += np.linspace(0.0001, 0.003, half, dtype=np.float32)
    coords[-1, mesh, 0] += 1  # separated control
    pairs = np.full((STEPS, 1799, 4), -1, dtype=np.int32)
    pairs[:half, 0, :2] = [a, b]
    pairs[half:, 0, :2] = [a, mesh]
    data.geom_xpos.assign(coords)
    data.geom_xquat.assign(quats)
    data.ncollision.fill_(STEPS)
    data.nacon.zero_()
    ctx.collision_pair[:STEPS].assign(np.ascontiguousarray(pairs[:, 0, :2]))
    ctx.collision_pairid.fill_(wp.vec2i(-1, -1))
    ctx.collision_worldid[:STEPS].assign(np.arange(STEPS, dtype=np.int32))
    convex_narrowphase(model, data, ctx, _collision_table_pairs(model)[0])
    total = int(data.nacon.numpy()[0])
    if data.overflow.numpy().any() or not 0 < total <= data.naconmax:
        raise RuntimeError("Invalid stock convex probe contact count or overflow")
    worlds = data.contact.worldid.numpy()[:total]
    counts = np.bincount(worlds, minlength=STEPS).astype(np.int32)
    if counts.max() > 4 or np.any(counts[:half] != 4) or not counts[half:].any() or counts[-1]:
        raise RuntimeError(f"Unexpected box probe contacts {counts}")
    inputs = dict(broadphase_count=np.ones(STEPS, dtype=np.int32), broadphase_pairs=pairs,
                  geom_xpos=coords.reshape(STEPS, -1), geom_xquat=quats.reshape(STEPS, -1),
                  geom_type=kinds, geom_size=model.geom_size.numpy()[0], geom_margin=model.geom_margin.numpy()[0],
                  geom_gap=model.geom_gap.numpy()[0], contact_count=counts)
    for name in ("geom", "geomcollisionid", "dist", "pos", "frame"):
        values = getattr(data.contact, name).numpy()[:total].reshape(total, -1)
        field = np.zeros((STEPS, data.njmax, values.shape[1]), dtype=values.dtype)
        for world, count in enumerate(counts):
            field[world, :count] = values[worlds == world]
        inputs["contact_" + name] = field.reshape(STEPS, -1)
    return inputs


def main():
    parser = ArgumentParser(description=__doc__)
    parser.add_argument("xml", type=Path)
    parser.add_argument("trace", type=Path, nargs="?", help="warp_newton.py --collision archive")
    parser.add_argument("output", type=Path)
    parser.add_argument("--box-probes", action="store_true")
    args = parser.parse_args()
    if bool(args.trace) == args.box_probes:
        parser.error("provide a collision archive or --box-probes")
    check_gpu_versions()
    with wp.ScopedDevice("cuda:0"):
        cpu = load(args.xml.resolve())
        model = mjw.put_model(cpu)
        if model.opt.ccd_iterations != 35:
            raise RuntimeError("Unexpected SONIC 089 GJK iteration limit")
        if args.box_probes:
            inputs = box_probes(cpu, model)
        else:
            with np.load(args.trace) as raw:
                inputs = {name: raw[name] for name in ("broadphase_count", "broadphase_pairs", "geom_xpos",
                          "geom_xquat", "geom_type", "geom_margin", "geom_gap", "geom_size", "contact_count",
                          "contact_geom", "contact_geomcollisionid", "contact_dist", "contact_pos", "contact_frame")}
        for name in ("geom_type", "geom_size", "geom_margin", "geom_gap"):
            np.testing.assert_array_equal(inputs[name], getattr(model, name).numpy().reshape(inputs[name].shape))
        for name in ("geom_dataid", "mesh_vertadr", "mesh_vertnum", "mesh_graphadr", "mesh_vert", "mesh_graph",
                     "mesh_polyadr", "mesh_polynum", "mesh_polynormal", "mesh_polyvertadr", "mesh_polyvertnum",
                     "mesh_polyvert", "mesh_polymapadr", "mesh_polymapnum", "mesh_polymap"):
            inputs[name] = getattr(model, name).numpy()
        inputs["ccd_tolerance"] = model.opt.ccd_tolerance.numpy()
        queue = inputs["broadphase_pairs"]
        active = np.arange(queue.shape[1])[None, :] < inputs["broadphase_count"][:, None]
        if np.any(queue[active][:, 2:] != -1):
            raise RuntimeError("Expected implicit geometry pairs without sensors")
        params = [wp.array(inputs["broadphase_count"], dtype=int), wp.array(queue, dtype=wp.vec4i),
                  wp.array(inputs["geom_xpos"].reshape(-1, 66, 3), dtype=wp.vec3),
                  wp.array(inputs["geom_xquat"].reshape(-1, 66, 4), dtype=wp.quat),
                  model.geom_type, model.geom_dataid, model.geom_size, model.geom_margin, model.geom_gap,
                  model.opt.ccd_tolerance, model.mesh_vertadr, model.mesh_vertnum, model.mesh_graphadr,
                  model.mesh_vert, model.mesh_graph, model.mesh_polynum, model.mesh_polyadr,
                  model.mesh_polynormal, model.mesh_polyvertadr, model.mesh_polyvertnum, model.mesh_polyvert,
                  model.mesh_polymapadr, model.mesh_polymapnum, model.mesh_polymap]
        if np.max(inputs["broadphase_count"]) > 96:
            raise RuntimeError("Unexpected candidate count for pinned AgiBot trajectory")
        rows = len(queue)*96
        params.extend(wp.zeros((rows, width), dtype=t) for width, t in [
            (80, wp.vec3), (80, int), (181, int), (181, wp.vec3), (181, float), (24, int)])
        overflow = wp.zeros(len(queue), dtype=int)
        seeds = wp.zeros(rows, dtype=GJKResult)
        out = wp.zeros((*queue.shape[:2], 65), dtype=float)
        epa = wp.zeros((*queue.shape[:2], 33), dtype=float)
        for first, second in ((2, 7), (3, 7), (6, 6), (6, 7), (7, 7)):
            for expand in (False, True):
                wp.launch(capture_kernel(first, second, expand), dim=queue.shape[:2], inputs=params,
                          outputs=[overflow, seeds, out, epa], block_dim=64)
        if overflow.numpy().any():
            raise RuntimeError("EPA overflow")
        inputs["convex_phase"] = out.numpy()
        inputs["convex_epa"] = epa.numpy()
        np.savez_compressed(args.output, **inputs)


if __name__ == "__main__":
    main()
