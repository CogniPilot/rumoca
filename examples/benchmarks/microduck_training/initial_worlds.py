# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Opt-in replication of MuJoCo Warp 3.8.1's initial data on its current device.

Check against the stock allocator using an exported MJB from the same scene.
For example, run initial_worlds.py rollout/scene.mjb --worlds 6144 --device cuda:0.
"""

import argparse
from contextlib import contextmanager
from dataclasses import fields, is_dataclass
from functools import wraps
from importlib.metadata import version
import json
from pathlib import Path
from time import perf_counter
from unittest.mock import patch

import mujoco
import mujoco_warp as mjwarp
import numpy as np
import warp as wp


def _repeat(row, worlds):
    """Copy the initialized prefix into a disjoint suffix on the same stream."""
    if row.shape[0] != 1 or not row.is_contiguous or row.requires_grad:
        raise ValueError(f"Expected one contiguous world, got {row.shape}")
    full = wp.empty((worlds, *row.shape[1:]), dtype=row.dtype, device=row.device)
    if row.size:
        wp.copy(full, row, count=row.size)
        copied = row.size
        while copied < full.size:
            count = min(copied, full.size - copied)
            wp.copy(full, full, dest_offset=copied, count=count)
            copied += count
    return full


def _expand(data, worlds):
    # In mujoco_warp/_src/types.py these arrays have runtime shapes.
    # All other repeated fields explicitly name "nworld" as their first axis.
    dynamic = {"qM", "qLD", "J", "J_colind", "J_rowadr", "J_rownnz"}
    size = 0
    for group in (data, data.efc):
        for field in fields(group):
            row = getattr(group, field.name)
            if not isinstance(row, wp.array) or field.name in {"nacon", "ncollision"}:
                continue
            shape = getattr(field.type, "shape", ())
            if field.name not in dynamic and shape[:1] != ("nworld",):
                raise ValueError(f"Unknown world dimension for {field.name}")
            full = _repeat(row, worlds)
            setattr(group, field.name, full)
            size += full.capacity
    data.nworld = worlds
    return size


def _stock_reason(data, worlds, args, options):
    if type(worlds) is not int or worlds <= 1:
        return "single world or custom world count"
    if data.ncon:
        return "populated contact list"
    if args or options.keys() - {"nconmax", "njmax"}:
        return "custom allocation options"
    capacity = options.get("nconmax")
    if type(capacity) is not int or capacity < 0:
        return "implicit or custom contact capacity"
    if version("mujoco-warp") != "3.8.1" or version("warp-lang") != "1.12.0":
        return "unverified Warp data layout"
    return None


@contextmanager
def batched_put_data():
    """Use around mjlab environment construction, outside the learner clock.

    Leave the full contact pool and the two global counters to put_data.
    With no initial contacts, global addressing contains no world-dependent
    entries. The default CCD capacity then equals the full contact capacity.
    Every other initialized row of Data and Constraint is the same MjData.
    Each world gets independent writable storage, including its padding.
    """
    reports = []
    original = mjwarp.put_data

    @wraps(original)
    def allocate(mjm, mjd, nworld=1, *args, **options):
        reason = _stock_reason(mjd, nworld, args, options)
        if reason:
            reports.append({"mode": "stock", "reason": reason})
            return original(mjm, mjd, nworld, *args, **options)
        capacity = options["nconmax"] * nworld
        data = original(mjm, mjd, nworld=1, naconmax=capacity, **options)
        if data.nworld != 1 or data.naconmax != capacity or data.naccdmax != capacity:
            raise ValueError("Unexpected initial contact pool layout")
        size = _expand(data, nworld)
        reports.append({"mode": "repeat", "worlds": nworld, "sites": mjm.nsite, "world_bytes": size})
        return data

    with patch.object(mjwarp, "put_data", allocate):
        yield reports


def _layout(array):
    return (
        array.shape, array.strides, array.dtype, array.device, array.capacity,
        array.is_contiguous, array.requires_grad, array.pinned,
    )


def _compare_array(name, a, b, stats):
    if _layout(a) != _layout(b):
        raise AssertionError(f"{name} layout differs: {_layout(a)} versus {_layout(b)}")
    if not a.size:
        return
    if name == "contact.geomcollisionid":
        # 3.8.1 allocates this scratch field with wp.empty, with no value contract.
        stats["uninitialized_bytes"][name] = a.capacity
        return
    # Bound host memory even for the large site transforms and dense Jacobian.
    chunk = max(1, (16 << 20) // a.strides[0])
    for start in range(0, a.shape[0], chunk):
        stop = min(start + chunk, a.shape[0])
        reference = a[start:stop].numpy().view(np.uint8)
        actual = b[start:stop].numpy().view(np.uint8)
        if not np.array_equal(reference, actual):
            raise AssertionError(f"{name} rows {start}:{stop} differ at the byte level")
        stats["compared_bytes"] += reference.nbytes


def _compare(reference, actual, stats, prefix=""):
    if type(reference) is not type(actual):
        raise AssertionError(f"{prefix} structure differs")
    for field in fields(reference):
        name = prefix + field.name
        a, b = getattr(reference, field.name), getattr(actual, field.name)
        if is_dataclass(a):
            _compare(a, b, stats, name + ".")
        elif isinstance(a, wp.array):
            _compare_array(name, a, b, stats)
            stats["arrays"] += 1
        elif a != b or type(a) is not type(b):
            raise AssertionError(f"{name} differs: {a} versus {b}")


def _measure(model, args):
    host = mujoco.MjData(model)
    mujoco.mj_forward(model, host)
    device = wp.get_device()
    if device.is_cuda:
        wp.synchronize_stream()
    start = perf_counter()
    data = mjwarp.put_data(model, host, nworld=args.worlds, nconmax=args.nconmax, njmax=args.njmax)
    if device.is_cuda:
        wp.synchronize_stream()
    return data, perf_counter() - start


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("scene", type=Path)
    parser.add_argument("--worlds", type=int, default=16)
    parser.add_argument("--device", default="cpu")
    parser.add_argument("--nconmax", type=int, default=35)
    parser.add_argument("--njmax", type=int, default=1500)
    parser.add_argument("--candidate-first", action="store_true")
    args = parser.parse_args()
    if args.worlds < 2:
        parser.error("select at least two worlds to exercise replication")
    model = mujoco.MjModel.from_binary_path(str(args.scene))
    with wp.ScopedDevice(args.device):
        if not args.candidate_first:
            reference, stock_s = _measure(model, args)
        with batched_put_data() as reports:
            actual, repeat_s = _measure(model, args)
        if reports[0]["mode"] != "repeat":
            raise ValueError(f"Replication not exercised: {reports[0]}")
        if args.candidate_first:
            reference, stock_s = _measure(model, args)
        stats = {"arrays": 0, "compared_bytes": 0, "uninitialized_bytes": {}}
        _compare(reference, actual, stats)
    print(json.dumps({
        **stats, **reports[0], "device": args.device, "stock_s": stock_s,
        "repeat_s": repeat_s, "candidate_first": args.candidate_first,
    }))


if __name__ == "__main__":
    main()
