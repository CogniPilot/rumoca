# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation
"""Untimed readback of NablaEngine's split G1 forward via its exported CUDA ABI.

Layout from The NablaEngine Authors' g1_engine/{step,host}.py and jax_ffi.py
at ac6f419. This calls the very same shared object loaded by JAX. No instrumented
kernels, and the JAX trajectory must be reproduced before any stages are saved.
"""
import ctypes as ct
from contextlib import ExitStack
from importlib.metadata import distribution

import numpy as np

from g1_reference import INPUTS


def check(status):
    if status:
        raise RuntimeError(f"NablaEngine G1 stage readback failed with CUDA error {status}")


def runtime():
    path = distribution("nvidia-cuda-runtime-cu12").locate_file("nvidia/cuda_runtime/lib/libcudart.so.12")
    api = ct.CDLL(str(path))
    ptr, size = ct.c_void_p, ct.c_size_t
    api.cudaMalloc.argtypes = [ct.POINTER(ptr), size]
    api.cudaFree.argtypes = [ptr]
    api.cudaMemset.argtypes = [ptr, ct.c_int, size]
    api.cudaMemcpy.argtypes = [ptr, ptr, size, ct.c_int]
    api.cudaMemcpy2D.argtypes = [ptr, size, ptr, size, size, size, ct.c_int]
    return api


def split(info, worlds):
    if (info["forward"] != "split" or info["forward_defines"] or info["maxcon"] != 64
            or info["nefc"] != 192 or info["clamp_implicit"][0] or info["elliptic"]):
        raise ValueError("Expected the unmodified split G1 forward")
    library = ct.CDLL(str(info["path"]))
    forward = library.dk_kv0_n3_forward
    forward.argtypes = ([ct.c_void_p, ct.c_int] + [ct.c_void_p] * 6
                        + [ct.c_int] * 2 + [ct.c_void_p] * 7)
    size = library.dk_kv0_n3_work_bytes
    size.restype = ct.c_longlong
    size.argtypes = [ct.c_int]
    # host.dk_work_bytes puts a 64-bucket order table after the Hand records.
    stride = size(1) - (32 + 2) * 64 * 4
    if (stride < 5908 * 4 or stride % 16 or size(0) != 32 * 64 * 4
            or size(worlds) != stride * worlds + (32 + 2 * worlds) * 64 * 4):
        raise ValueError("Unexpected split workspace layout")
    return forward, size(worlds), stride


def geometry(hand, contacts, pairs, tick):
    """Extract active entries only, checking every index against the external outputs."""
    batch = len(hand)
    ints = hand.view("<i4")
    if not np.array_equal(ints[:, 4540:4543], tick[:, 107:110]) or np.any(ints[:, 4543]):
        raise ValueError("Inconsistent split G1 row counts")
    active = np.arange(64) < tick[:, 107:108]
    pair = ints[:, 4220:4284]
    dim = ints[:, 4284:4348]
    row = ints[:, 4348:4412]
    nr = ints[:, 4412:4476]
    nd = ints[:, 4476:4540]
    if (not np.array_equal(pair[active], pairs[active])
            or not np.array_equal(nr[active], np.where(dim[active] == 3, 4, 1))
            or not np.array_equal(row[active], (tick[:, 109:110] + np.cumsum(nr, axis=1) - nr)[active])
            or not np.array_equal(nr.sum(axis=1) + tick[:, 109], tick[:, 108])
            or np.any((nd[active] < 0) | (nd[active] > 16))):
        raise ValueError("Invalid contact support in split forward")
    ids = np.stack((pair, dim, nd), axis=2)
    distance = hand[:, 5076:5140, None]
    point = hand[:, 5140:5332].reshape(batch, 64, 3)
    frame = hand[:, 5332:5908].reshape(batch, 64, 9)
    observed = np.concatenate((pair[..., None], distance, point, frame[..., :3]), axis=2)
    if not np.array_equal(observed[active], contacts[active]):
        raise ValueError("Split G1 contacts disagree with the exported geometry")
    dof = hand[:, 4692:4948].view("u1").reshape(batch, 64, 16)
    jac = hand[:, 1084:4156].reshape(batch, 64, 3, 16)
    used = np.arange(16) < nd[..., None]
    if np.any(dof[used] >= 35):
        raise ValueError("Unexpected G1 Jacobian column")
    columns = np.where(used, dof + 1, 0)
    jac = np.where(used[:, :, None, :], jac, 0).reshape(batch, 64, 48)
    result = np.concatenate((ids, distance, point, frame, columns, jac), axis=2).astype("<f4")
    if not np.isfinite(result[active]).all():
        raise ValueError("Nonfinite G1 geometry")
    return result


def capture(folder, worlds, engine, api, pool):
    forward, work_size, stride = engine

    def alloc(size):
        buf = ct.c_void_p()
        check(api.cudaMalloc(ct.byref(buf), size))
        pool.callback(lambda: check(api.cudaFree(buf)))
        return buf

    def upload(values):
        buf = alloc(values.nbytes)
        check(api.cudaMemcpy(buf, values.ctypes.data, values.nbytes, 1))
        return buf

    inputs = [upload(np.fromfile(folder / f"{key}.bin", "<f4").reshape(worlds, width))
              for key, width in INPUTS.items()]
    results = [np.empty((worlds, width), dtype) for width, dtype in
               [(36, "<f4"), (35, "<f4"), (35, "<f4"), (4, "<i4")]]
    outputs = [alloc(x.nbytes) for x in results]
    contacts, work = alloc(worlds * 64 * 8 * 4), alloc(work_size)
    ticks = np.fromfile(folder / "ticks.bin", "<f4").reshape(worlds, 4, 110)
    # Hand begins with packed M, qsm, qacc0, efc_D and efc_aref.
    pairs = np.fromfile(folder / "pairs.bin", "<i4").reshape(worlds, 4, 64, 2)
    hand = np.empty((worlds, 5908), "<f4")
    visible = np.empty((worlds, 64, 8), "<f4")
    stages, points = [], []
    for i in range(4):
        check(api.cudaMemset(work, 0, work_size))
        check(forward(None, worlds, *inputs, 10, 1, *outputs, contacts, None, work))
        for buf, host in zip(outputs, results, strict=True):
            check(api.cudaMemcpy(host.ctypes.data, buf, host.nbytes, 2))
        actual = np.concatenate(results[:3], axis=1)
        if (not np.array_equal(actual.view("<u4"), ticks[:, i, :106].view("<u4"))
                or not np.array_equal(results[3][:, :3], ticks[:, i, 106:109])
                or results[3][:, 3].any()):
            raise ValueError(f"{folder.name} step {i+1} disagrees with JAX")
        width = hand.strides[0]
        check(api.cudaMemcpy2D(hand.ctypes.data, width, work, stride, width, worlds, 2))
        check(api.cudaMemcpy(visible.ctypes.data, contacts, visible.nbytes, 2))
        points.append(geometry(hand, visible, pairs[:, i, :, 0], ticks[:, i]))
        words = hand[:, 630:1084]
        rows = words[:, 70:].reshape(worlds, 2, 192)
        rows.transpose(0, 2, 1)[np.arange(192) >= results[3][:, 2:3]] = 0
        if not np.isfinite(words).all():
            raise ValueError("Nonfinite split forward result")
        stages.append(words.copy())
        outputs[:3], inputs[:3] = inputs[:3], outputs[:3]
    active = np.arange(64) < ticks[:, :, 107:108]
    np.stack(points, axis=1)[active].tofile(folder / "contacts.bin")
    trace = np.stack(stages, axis=1)
    trace[:, :, :70].tofile(folder / "smooth.bin")
    trace[:, :, 70:].tofile(folder / "rows.bin")
    print(f"{folder.name} {worlds} split G1 trajectories matched JAX bitwise", flush=True)


def read_stages(info, worlds, output, cases):
    api = runtime()
    engine = split(info, worlds)
    for case in cases:
        with ExitStack() as pool:
            capture(output / case, worlds, engine, api, pool)


def newton_prefixes(folder, worlds, device):
    """Replay the untimed first two Newton updates on the original pre-step states.

    Nabla records the Hessian at the *end* of the step. Its zero-iteration
    tape factors the starting active set, the one used by the first search.
    """
    import jax
    from nablaengine import fixtures, jax_ffi
    from nablaengine.g1_engine import tape

    model, _ = fixtures.load_model()
    if tape.factor_forms(model)["L_H"] != "dense":
        raise ValueError("Expected a dense Newton factor")
    ticks = np.fromfile(folder / "ticks.bin", "<f4").reshape(worlds, 4, 110)
    inputs = [np.fromfile(folder / f"{key}.bin", "<f4").reshape(worlds, width)
              for key, width in INPUTS.items()]
    inputs[4] = inputs[4].reshape(worlds)
    frames = []
    for i in range(4):
        state = tuple(jax.device_put(x, device) for x in inputs)
        traces = []
        for cap in (0, 1, 2):
            _, _, warm, info, records = jax_ffi.forward(*state, iterations=cap, substeps=1, tape=True)
            trace = tape.decode(np.asarray(records).reshape(worlds, -1), model)
            if (trace["unsupported"].any() or np.any(trace["niter"] != np.minimum(ticks[:, i, 106], cap))
                    or not np.array_equal(trace["qacc"], warm)
                    or not np.array_equal(np.asarray(info)[:, 1:3], ticks[:, i, 107:109])):
                raise ValueError(f"{folder.name} invalid Newton prefix at tick {i+1}, cap {cap}")
            traces.append(trace)
        zero, one, two = traces[:3]
        # A cap is an upper bound. If the first step converged, the last
        # direction for the second replay still used the starting factor.
        again = ticks[:, i, 106:107] > 1
        second = np.where(again, one["L_H"], zero["L_H"])
        frames.append(np.concatenate((one["qacc"], one["qacc_adv"], zero["L_H"],
                                      two["qacc"], two["qacc_adv"], second), axis=1))
        inputs[:3] = np.split(ticks[:, i, :106], [36, 71], axis=1)
    output = np.stack(frames, axis=1)
    if output.shape != (worlds, 4, 1400) or not np.isfinite(output).all():
        raise ValueError("Bad G1 initial Newton evidence")
    output.astype("<f4").tofile(folder / "newton.bin")
