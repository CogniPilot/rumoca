# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation
"""External MuJoCo Warp comparison on the saved NablaEngine G1 inputs.

Run from the pinned NablaEngine checkout in its MuJoCo Warp environment.
The graph and allocation protocol follow scripts/paper_bench/mjw_native.py
(2026 The NablaEngine Authors). Each timed graph restores four device arrays
and runs four 5 ms physics steps. Domain randomization stays outside capture.
"""

import argparse
import csv
from importlib.metadata import version
from pathlib import Path
import sys

import mujoco
import mujoco_warp as mjw
import numpy as np
import warp as wp

sys.path.insert(0, str(Path.cwd() / "scripts/paper_bench"))
import common
import mjw_native
from g1_reference import CASE_LISTS, INPUTS, digest, fields, provenance, sample, write_case, write_ticks, write_tsv


def load_inputs(root, name, worlds):
    manifest = root / "sha256.tsv"
    hashes = None
    if manifest.exists():
        with manifest.open(encoding="utf-8") as f:
            hashes = {r["path"]: r["sha256"] for r in csv.DictReader(f, delimiter="\t")}
    host = []
    for key, width in INPUTS.items():
        rel = f"{name}/{key}.bin"
        path = root / rel
        if (path.stat().st_size != 4 * worlds * width
                or (hashes is not None and hashes.get(rel) != digest(path))):
            raise ValueError(f"Wrong size or hash for {rel}")
        host.append(np.fromfile(path, "<f4").reshape((worlds, width) if width > 1 else (worlds,)))
    return fields(host, INPUTS, worlds)


def prepare(worlds, align_solver_budget):
    model = mujoco.MjModel.from_binary_path(str(common.FIXTURES / "g1_train.mjb"))
    model.opt.iterations = 10
    if align_solver_budget:
        model.opt.ls_iterations = 40
    model.opt.disableflags |= int(mujoco.mjtDisableBit.mjDSBL_SENSOR)
    state = mujoco.MjData(model)
    mujoco.mj_forward(model, state)
    gpu = mjw.put_model(model, batch_sizes={"pair_friction": worlds, "body_ipos": worlds})
    if align_solver_budget:
        # put_model applies a 1e-6 floor. The opt-in sensitivity arm requests
        # the same outer threshold after upload, leaving Warp's solver intact.
        gpu.opt.tolerance.fill_(1.e-8)
    gpu.opt.warn_overflow = int(gpu.opt.warn_overflow) & ~iteration_bits()
    capacity, source = mjw_native.procedure_capacity(worlds)
    if source["source"] != mjw_native.CAPACITY_FILE:
        raise ValueError("Expected the pinned procedure capacity file")
    data = mjw.put_data(model, state, nworld=worlds, **capacity)
    if data.naconmax != capacity["naconmax"] or data.njmax != capacity["njmax"]:
        raise ValueError("MuJoCo Warp changed the requested procedure capacity")
    return model, gpu, data, capacity


def randomize(model, gpu, host):
    meta = common.meta()
    n = len(host["friction"])
    friction = np.broadcast_to(model.pair_friction, (n, *model.pair_friction.shape)).astype(np.float32)
    friction[:, meta["foot_pairs"], :2] = host["friction"][:, None, None]
    offsets = np.broadcast_to(model.body_ipos, (n, *model.body_ipos.shape)).astype(np.float32)
    offsets[:, model.body(meta["torso_body"]).id] += host["com"]
    gpu.pair_friction.assign(friction)
    gpu.body_ipos.assign(offsets)


def iteration_bits():
    return int(mjw.OverflowType.ITERATIONS | mjw.OverflowType.LS_ITERATIONS)


def read_state(data, worlds):
    # Iteration limits are part of the pinned Newton configuration. Preserve
    # the complete sticky flags separately from the hard failure column.
    flags = data.overflow.numpy().astype(np.int64)
    errors = flags & ~iteration_bits()
    total = int(data.nacon.numpy()[0])
    rows = data.nefc.numpy()
    if np.any(errors) or not 0 <= total <= data.naconmax or np.any(rows > data.njmax):
        raise ValueError(f"Warp capacity or physics overflow {int(np.bitwise_or.reduce(errors)):#x}")
    lanes = data.contact.worldid.numpy()[:total]
    if np.any(lanes < 0) or np.any(lanes >= worlds):
        raise ValueError("Invalid contact world index")
    counts = np.bincount(lanes, minlength=worlds)
    info = np.column_stack((data.solver_niter.numpy(), counts, rows, errors))
    state = (data.qpos.numpy(), data.qvel.numpy(), data.qacc_warmstart.numpy())
    if any(not np.isfinite(x).all() for x in state):
        raise ValueError("Nonfinite MuJoCo Warp state")
    return (*state, info), flags.astype("<u4")


def pair_table(model):
    # Pair numbers are the stable MJB indices used in the upstream tape.
    pairs = np.full((model.ngeom, model.ngeom), -1, dtype=np.int32)
    for i, (a, b) in enumerate(zip(model.pair_geom1, model.pair_geom2, strict=True)):
        if pairs[a, b] >= 0:
            raise ValueError("Ambiguous contact pair in G1 fixture")
        pairs[a, b] = pairs[b, a] = i
    return pairs


def contact_ids(data, totals, pairs):
    n = int(totals.sum())
    counts = totals.astype(np.int64)
    if np.any(counts > 64):
        raise ValueError("World exceeds the 64-contact replay capacity")
    ids = np.full((len(counts), 64), -1, dtype="<i4")
    geom = data.contact.geom.numpy()[:n]
    if np.any(geom < 0) or np.any(geom >= len(pairs)):
        raise ValueError("Invalid Warp geometry index")
    pair = pairs[geom[:, 0], geom[:, 1]]
    if np.any(pair < 0):
        raise ValueError("Warp produced a contact outside the explicit pair set")
    lanes = data.contact.worldid.numpy()[:n]
    order = np.argsort(lanes, kind="stable")
    starts = counts.cumsum() - counts
    ids[lanes[order], np.arange(n) - starts[lanes[order]]] = pair[order]
    return ids


def record_ticks(folder, gpu, data, reset, sources, timed, pairs):
    """Untimed diagnostic replay of the four steps, checking capacity after each."""
    for key, destination in reset.items():
        wp.copy(destination, sources[key])
    data.overflow.zero_()
    steps, counts, smooth, ids = [], [], [], []
    for _ in range(4):
        mjw.step(gpu, data)
        wp.synchronize()
        (q, v, w, info), _ = read_state(data, len(timed[0]))
        if np.any(data.ne.numpy()) or np.any(data.nf.numpy()):
            raise ValueError("Unexpected equality or friction loss in G1 reference")
        steps.append((q.copy(), v.copy(), w.copy()))
        counts.append(np.column_stack((info[:, :3], data.nl.numpy())))
        ids.append(contact_ids(data, info[:, 1], pairs))
        smooth.append(np.concatenate((data.qfrc_smooth.numpy(), data.qacc_smooth.numpy()), axis=1))
    write_ticks(folder, [np.stack(x, axis=1) for x in zip(*steps)], np.stack(counts, axis=1))
    np.stack(smooth, axis=1).astype("<f4").tofile(folder / "smooth.bin")
    np.stack(ids, axis=1).astype("<i4").tofile(folder / "pair_ids.bin")
    # Default Warp reductions may reorder between calls. Keep the timed result intact.
    delta = [np.max(np.abs(x-y)) for x, y in zip(steps[-1], timed[:3], strict=True)]
    print(f"{folder.name} diagnostic vs timed max changes q, v, warm: {delta}", flush=True)


def capture(args, model, gpu, data):
    pairs = pair_table(model)
    reset = {"q": data.qpos, "v": data.qvel, "w": data.qacc_warmstart, "u": data.ctrl}
    sources = {key: wp.zeros_like(array) for key, array in reset.items()}

    def interval():
        for key, destination in reset.items():
            wp.copy(destination, sources[key])
        for _ in range(4):
            mjw.step(gpu, data)

    graph = None
    for name in args.cases.split(","):
        host = load_inputs(args.inputs, name, args.worlds)
        randomize(model, gpu, host)
        for key, source in sources.items():
            source.assign(host[key])
        if graph is None:
            interval()
            wp.synchronize()
        data.overflow.zero_()
        interval()
        wp.synchronize()
        read_state(data, args.worlds)
        if graph is None:
            with wp.ScopedCapture() as recording:
                interval()
            graph = recording.graph
        rounds, timing = sample(lambda: wp.capture_launch(graph), wp.synchronize)
        results, flags = read_state(data, args.worlds)
        folder = args.output / name
        write_case(folder, args.worlds, host.values(), results, rounds, timing)
        flags.tofile(folder / "overflow.bin")
        print(f"{name} iteration-limit flags {np.count_nonzero(flags)}/{args.worlds}", flush=True)
        record_ticks(folder, gpu, data, reset, sources, results, pairs)


def contact_boundaries(inputs, output, model, worlds, cases):
    """Independent FP64 check of first-step pair disagreements, after every timer."""
    state = mujoco.MjData(model)
    records = []
    for name in cases:
        a = np.fromfile(inputs / name / "pairs.bin", "<i4").reshape(worlds, 4, 64, 2)[:, 0, :, 0]
        b = np.fromfile(output / name / "pair_ids.bin", "<i4").reshape(worlds, 4, 64)[:, 0, :]
        q = np.fromfile(inputs / name / "q.bin", "<f4").reshape(worlds, 36)
        different = np.any(np.sort(a, axis=1) != np.sort(b, axis=1), axis=1)
        for i in np.flatnonzero(different):
            # Only positions determine these contacts. Friction and inertial COM
            # offsets vary by world, but never change the collision geometry.
            state.qpos[:] = q[i]
            mujoco.mj_forward(model, state)
            for p in np.union1d(a[i], b[i]):
                na = int(np.count_nonzero(a[i] == p))
                nb = int(np.count_nonzero(b[i] == p))
                if p < 0 or na == nb:
                    continue
                g, h = model.pair_geom1[p], model.pair_geom2[p]
                count = sum(set(c.geom) == {g, h} for c in state.contact)
                gap = ""
                if (model.geom_type[g] == mujoco.mjtGeom.mjGEOM_PLANE
                        and model.geom_type[h] == mujoco.mjtGeom.mjGEOM_CAPSULE):
                    normal = state.geom_xmat[g].reshape(3, 3)[:, 2]
                    axis = state.geom_xmat[h].reshape(3, 3)[:, 2]
                    center = (state.geom_xpos[h] - state.geom_xpos[g]) @ normal
                    radius, half = model.geom_size[h, :2]
                    signed = center - radius + np.array([-half, half]) * (axis @ normal)
                    gap = signed[np.argmin(abs(signed))]
                records.append((name, i, p, g, h, model.geom(h).name, na, nb, count, gap))
    write_tsv(output / "contact_boundaries.tsv",
              ("case", "world", "pair", "geom1", "geom2", "name", "nabla", "warp",
               "mujoco_f64", "nearest_endpoint_gap_m"), records)
    print(f"{len(records)} first-step pair multiplicity differences, all worlds retained")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--worlds", type=int, choices=(1, 4096), required=True)
    parser.add_argument("--inputs", type=Path, required=True)
    parser.add_argument("--cases", choices=CASE_LISTS, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--align-solver-budget", action="store_true")
    args = parser.parse_args()
    if (common.QUICK or version("mujoco") != "3.17.0" or version("mujoco-warp") != "3.17.0"
            or version("warp-lang") != "1.18.0" or not wp.get_device().is_cuda):
        parser.error("Expected full CUDA protocol with MuJoCo and MuJoCo Warp 3.17.0, Warp 1.18.0")
    model, gpu, data, capacity = prepare(args.worlds, args.align_solver_budget)
    capture(args, model, gpu, data)
    contact_boundaries(args.inputs, args.output, model, args.worlds, args.cases.split(","))
    settings = {
        "cases": args.cases,
        "warp.capacity": "procedure", "warp.protocol_sha256": digest(mjw_native.__file__),
        "warp.solver_budget": "aligned" if args.align_solver_budget else "procedure",
        "warp.contact_ids": "mjb-pair-v1", "warp.boundaries": "geometry-f64-v1",
        "warp.capacity_sha256": digest(common.REPO / mjw_native.CAPACITY_FILE),
        "warp.toolkit": wp.get_cuda_toolkit_version(), "warp.driver": wp.get_cuda_driver_version(),
        "warp.timestep": model.opt.timestep, "warp.graph_reset": "qpos qvel qacc_warmstart ctrl",
        "warp.iteration_mask": iteration_bits(), "warp.is_sparse": gpu.is_sparse, **capacity,
    }
    for key in ("solver", "cone", "integrator", "ls_iterations", "graph_conditional", "warn_overflow"):
        settings[f"warp.{key}"] = getattr(gpu.opt, key)
    for key in ("tolerance", "ls_tolerance"):
        settings[f"warp.{key}"] = float(getattr(gpu.opt, key).numpy().flat[0])
    provenance(args.output, args.worlds, wp.get_device().name, __file__,
               ("mujoco", "mujoco-warp", "warp-lang", "numpy"), settings)


if __name__ == "__main__":
    main()
