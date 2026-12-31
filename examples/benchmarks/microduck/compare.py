# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Compare the native physics audit to its paired Pollen trace, one tick at a time."""

import argparse
import json
from pathlib import Path

import numpy as np

from self_contact import _array, _update


def fields(out, n):
    for name, width in (("xpos", 54), ("xquat", 72), ("xanchor", 48), ("xaxis", 48),
                        ("geom_xpos", 219), ("qacc_warmstart", 21), ("qpos", 22), ("qvel", 21)):
        yield name, _array(out, name, (n, width))
    smooth = _array(out, "smooth", (n, 219))
    for i, name in enumerate(("qfrc_bias", "qfrc_actuator", "qfrc_smooth")):
        yield name, smooth[:, 156 + i*21:177 + i*21]
    # Unused force slots between the accelerations and the counts are padding.
    advance = np.fromfile(out / "advanced.bin", "<f4").reshape(n, -1)
    if advance.shape[1] < 129:
        raise ValueError("Truncated Newton buffer")
    for i, name in enumerate(("qacc_smooth", "qacc", "qfrc_constraint")):
        yield name, advance[:, i*21:(i+1)*21]
    for name, count in (("solver_niter", advance[:, -2:-1]), ("nefc", advance[:, -1:])):
        if not np.all((count >= 0) & (count <= advance.shape[1]) & (count == np.floor(count))):
            raise ValueError(f"Invalid {name} at {out}")
        yield name, count.astype("<i4")


def floor(stats, ref, out, tick, feet, n):
    geom = _array(ref, "contact_geom", (-1, 2), "<i4")
    worlds = _array(ref, "contact_worldid", len(geom), "<i4")
    if np.any((worlds < 0) | (worlds >= n)):
        raise ValueError("Invalid contact world")
    points = np.column_stack((_array(ref, "contact_dist", len(geom)),
                              _array(ref, "contact_pos", (len(geom), 3))))
    actual = np.fromfile(out / "contact.bin", "<f4").reshape(n, 2, 4, 14)
    if not np.isfinite(actual[..., 4]).all():
        raise ValueError("Invalid contact flags")
    for foot, sole in enumerate(feet):
        # A self-contact can have the same second geometry as a floor contact.
        mask = (geom[:, 0] == 0) & (geom[:, 1] == sole)
        for w in range(n):
            target = points[mask & (worlds == w)]
            entries = actual[w, foot]
            got = entries[entries[:, 4] >= 0, :4]
            if not np.isfinite(got).all():
                raise ValueError("Nonfinite floor point")
            stats["reference_points"] += len(target)
            stats["native_points"] += len(got)
            if len(target) != len(got):
                stats["different_counts"] += 1
                stats.setdefault("first_count_change", dict(tick=tick, world=w, foot=foot,
                                                           reference=len(target), native=len(got)))
            elif len(target):
                _update(stats, f"floor_{foot}", target, got, tick, w)


def compare(scene, audit, ticks):
    initial = scene / "initial"
    n = json.loads((initial / "layout.json").read_text())["worlds"]
    pairs = _array(initial, "nxn_geom_pair_filtered", (-1, 2), "<i4")
    feet = pairs[pairs[:, 0] == 0, 1]
    if n < 1 or ticks < 1 or len(np.unique(feet)) != 2 or len(feet) != 2:
        raise ValueError("Expected at least one world and tick and two distinct soles")
    stats = dict(ticks=ticks, worlds=n, errors={}, reference_points=0, native_points=0,
                 different_counts=0)
    velocity = []
    for tick in range(ticks):
        ref = scene / "oracle" / f"tick{tick:04}"
        out = audit / f"tick{tick:04}"
        for name, got in fields(out, n):
            if not np.isfinite(got).all():
                raise ValueError(f"Nonfinite {name} at {out}")
            target = _array(ref, name, got.shape, got.dtype)
            for w in range(n):
                _update(stats, name, target[w], got[w], tick, w)
            if name == "qvel":
                velocity.extend(np.max(np.abs(got.astype(np.float64) - target), axis=1))
        floor(stats, ref, out, tick, feet, n)
    stats["world_tick_max_velocity_error"] = dict(zip(
        ("median", "p99", "worst"), np.quantile(velocity, [0.5, 0.99, 1]).tolist()))
    stats["checked_fields_bitwise_equal"] = stats["different_counts"] == 0 and all(
        row["bit_mismatches"] == 0 for row in stats["errors"].values())
    return stats


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("scene", type=Path)
    parser.add_argument("audit", type=Path)
    parser.add_argument("--ticks", type=int, default=96)
    parser.add_argument("--require-exact", action="store_true")
    args = parser.parse_args()
    result = compare(args.scene, args.audit, args.ticks)
    print(json.dumps(result, sort_keys=True, indent=2))
    raise SystemExit(1 if args.require_exact and not result["checked_fields_bitwise_equal"] else 0)
