# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Compare 3.8.1 mesh contacts in anchored, native Pollen diagnostic dumps.

The reference atomically allocates four-row blocks. For two bodies on one
floating base, all three translation columns of the relative contact Jacobian
vanish. A sole against the floor necessarily has a nonzero translation column.
This identifies each self block independently of the candidate traversal order.
No data from a reference step enters the native contact kernel.
"""

import argparse
import itertools
import json
from pathlib import Path

import numpy as np


def _array(root, name, shape, dtype="<f4"):
    path = root / f"{name}.bin"
    data = np.fromfile(path, dtype=dtype).reshape(shape)
    if not np.isfinite(data).all():
        raise ValueError(f"Non-finite field {path}")
    return data


def _reference_rows(path, n):
    jacobian = _array(path, "efc_J", (n, -1, 24))
    tail = np.stack([_array(path, "efc_" + k, jacobian.shape[:2])
                     for k in ("vel", "aref", "D", "frictionloss")], axis=-1)
    return np.concatenate((jacobian, tail), axis=-1)


def _blocks(rows, start, used):
    if not 0 <= start <= used <= len(rows) or (used - start) % 4:
        raise ValueError(f"Unexpected pyramidal interval [{start}, {used})")
    contacts = rows[start:used].reshape(-1, 4, 28)
    internal = (contacts[:, :, :3] == 0).all(axis=-1)
    if (internal.any(axis=1) != internal.all(axis=1)).any():
        raise ValueError("Jacobian changes base support within a four-edge block")
    indices = np.flatnonzero(internal[:, 0])
    return start + 4 * indices, contacts[indices]


def _align(reference, actual):
    """Warp contact allocation can permute points. Never permute edges or columns."""
    if len(reference) <= 1:
        return actual
    # A pair contributes at most four witnesses. Use pair-local assignment for
    # positions. For more than four total blocks avoid factorial enumeration.
    if len(reference) <= 4:
        order = min(itertools.permutations(range(len(reference))),
                    key=lambda p: np.abs(reference - actual[list(p)]).max())
        return actual[list(order)]
    remaining = list(range(len(reference)))
    order = []
    for row in reference:
        i = min(remaining, key=lambda j: np.abs(row - actual[j]).max())
        order.append(i)
        remaining.remove(i)
    return actual[order]


def _changed(a, b):
    return not np.array_equal(a.view("<u4"), b.view("<u4"))


def _row_inputs_match(ref, out, world, n):
    spatial = _array(out, "spatial", (n, 21, 26))[world]
    axes = _array(ref, "cdof", (n, 21, 6))[world]
    # All self-collision candidates are descendants of the floating base (body 2).
    root = _array(ref, "subtree_com", (n, 18, 3))[world, 2]
    return not (_changed(spatial[:, :6], axes) or _changed(spatial[1, 13:16], root))


def _update(stats, name, ref, actual, tick, world):
    field = stats["errors"].setdefault(name, dict(values=0, bit_mismatches=0, max_abs=0.0))
    field["values"] += ref.size
    field["bit_mismatches"] += int(np.count_nonzero(ref.view("<u4") != actual.view("<u4")))
    error = np.abs(actual.astype(np.float64) - ref)
    if error.size and error.max() > field["max_abs"]:
        i = np.unravel_index(error.argmax(), error.shape)
        field.update(max_abs=float(error[i]), tick=tick, world=world, index=list(map(int, i)),
                     reference=float(ref[i]), native=float(actual[i]))


def _tick(stats, ids, scene, audit, tick):
    ref, out = scene / "oracle" / f"tick{tick:04}", audit / f"tick{tick:04}"
    used = _array(ref, "nefc", (-1,), "<i4")
    n = len(used)
    prefix = _array(ref, "nf", n, "<i4") + _array(ref, "nl", n, "<i4")
    geom = _array(ref, "contact_geom", (-1, 2), "<i4")
    worlds = _array(ref, "contact_worldid", len(geom), "<i4")
    if np.any((worlds < 0) | (worlds >= n)):
        raise ValueError("Invalid world id")
    self_mask = (geom != 0).all(axis=1)
    expected = np.bincount(worlds[self_mask], minlength=n)
    # Pollen's 28th sensor value is the self-contact found count. Check the
    # actual reference reading separately from grouping the contact buffer.
    measured = _array(ref, "sensordata", (n, 28))[:, 27]
    if not np.array_equal(measured, expected):
        raise ValueError(f"Stock sensor disagrees with self-contact list at tick {tick}")
    native = _array(out, "self_found", n)
    matches = _array(out, "self_contacts", (n, len(ids), 4, 14))
    active = matches[..., 4] >= 0
    if np.any(native != active.sum(axis=(1, 2))):
        raise ValueError(f"Inconsistent self-contact count at tick {tick}")
    stats["world_ticks"] += n
    stats["peak_rows"] = max(stats["peak_rows"], int(used.max()))
    stats["reference_contacts"] += int(expected.sum())
    stats["native_contacts"] += int(native.sum())
    stats["sensor_mismatches"] += int(np.count_nonzero(measured != native))
    if not (self_mask.any() or active.any()):
        return
    points = np.concatenate([_array(ref, "contact_" + key, (len(geom), width))
                             for key, width in (("dist", 1), ("pos", 3), ("frame", 9))], axis=1)
    efc = _reference_rows(ref, n)
    rows = _array(out, "rows", (n, -1, 28))
    for w in np.flatnonzero((expected + native) > 0).tolist():
        for i, pair in enumerate(ids):
            target = points[(worlds == w) & (geom == pair).all(axis=1)]
            observed = np.delete(matches[w, i, active[w, i]], 4, axis=1)
            if len(observed) != len(target):
                stats["pair_mismatches"].append([tick, w, pair.tolist(), len(target), len(observed)])
                continue
            aligned = _align(target, observed)
            if _changed(aligned, observed):
                stats["witness_order_changes"].append([tick, w, pair.tolist()])
            observed = aligned
            for name, section in (("depth", slice(1)), ("position", slice(1, 4)), ("frame", slice(4, 13))):
                _update(stats, name, target[:, section], observed[:, section], tick, w)
        ref_at, ref_blocks = _blocks(efc[w], prefix[w], used[w])
        if len(ref_blocks) != expected[w]:
            raise ValueError(f"Reference contact/Jacobian mismatch at tick {tick} world {w}")
        end = int(np.count_nonzero(rows[w, :, 26] > 0))
        if end != used[w]:
            stats["row_count_mismatches"].append([tick, w, int(used[w]), end])
        if end < prefix[w] or (end-prefix[w]) % 4:
            continue
        at, blocks = _blocks(rows[w], prefix[w], end)
        if len(blocks) != len(ref_blocks):
            stats["block_count_mismatches"].append([tick, w, len(ref_blocks), len(blocks)])
            continue
        if not np.array_equal(ref_at, at):
            stats["offset_changes"].append([tick, w, ref_at.tolist(), at.tolist()])
        aligned = _align(ref_blocks, blocks)
        if _changed(aligned, blocks):
            stats["block_order_changes"].append([tick, w])
        blocks = aligned
        equal_inputs = _row_inputs_match(ref, out, w, n)
        if not equal_inputs:
            stats["different_spatial_inputs"].append([tick, w])
        else:
            stats["same_spatial_input_rows"] += len(blocks)*4
            stats["same_spatial_row_mismatches"] += int(np.count_nonzero(
                ref_blocks.view("<u4") != blocks.view("<u4")))
        for name, section in (("J", slice(24)), ("velocity", 24), ("aref", 25), ("D", 26), ("frictionloss", 27)):
            _update(stats, name, ref_blocks[:, :, section], blocks[:, :, section], tick, w)


def compare(scene, audit, ticks=96):
    """Return raw comparison metrics. Bitwise and ordered equality are separate."""
    scene, audit = Path(scene), Path(audit)
    pairs = _array(scene / "initial", "nxn_geom_pair_filtered", (-1, 2), "<i4")
    ids = pairs[(pairs != 0).all(axis=1)]
    if len(ids) != 4 or ticks < 1:
        raise ValueError("Expected four mesh candidates and at least one tick")
    stats = dict(ticks=ticks, world_ticks=0, reference_contacts=0, native_contacts=0, peak_rows=0,
                 sensor_mismatches=0, pair_mismatches=[], row_count_mismatches=[],
                 block_count_mismatches=[], offset_changes=[], witness_order_changes=[],
                 block_order_changes=[], different_spatial_inputs=[], same_spatial_input_rows=0,
                 same_spatial_row_mismatches=0, errors={})
    for t in range(ticks):
        _tick(stats, ids, scene, audit, t)
    complete = (stats["reference_contacts"] > 0 and not stats["sensor_mismatches"] and
                not stats["pair_mismatches"] and not stats["row_count_mismatches"] and
                not stats["block_count_mismatches"] and
                stats["errors"].get("J", {}).get("values") == 96 * stats["reference_contacts"])
    stats["bitwise_equal_after_alignment"] = complete and all(
        v["bit_mismatches"] == 0 for v in stats["errors"].values())
    stats["ordered_equal"] = stats["bitwise_equal_after_alignment"] and not any(
        stats[key] for key in ("offset_changes", "witness_order_changes", "block_order_changes"))
    return stats


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("scene", type=Path)
    parser.add_argument("audit", type=Path)
    parser.add_argument("--ticks", type=int, default=96)
    args = parser.parse_args()
    report = compare(args.scene, args.audit, args.ticks)
    print(json.dumps(report, sort_keys=True))
    raise SystemExit(0 if report["ordered_equal"] else 1)
