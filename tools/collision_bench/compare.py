"""Compare native collision queries on identical deterministic binary64 geometry."""

from __future__ import annotations

import argparse
import hashlib
import json
import math
import os
from pathlib import Path
import platform
import random
import re
import statistics
import subprocess


def corpus():
    rng = random.Random(31027)
    for kind in ("sphere_sphere", "sphere_box"):
        # Rational face contacts include exact tangency, tiny gaps and penetrations.
        cases = []
        for delta in (0, -0.125, 0.125, -2**-30, 2**-30):
            cases.append(((1.5 + delta, 0, 0), 0.5, (0, 0, 0), (1, 0.75, 0.25)))
        for offset in ((0, 0, 0), (0.25, 0, 0), (1.5, 1.5, 0), (1.5, 1.5, 1.5)):
            cases.append((offset, 0.5, (0, 0, 0), (1, 0.75, 0.25)))
        for i in range(512):
            center = tuple(rng.uniform(-20, 20) for _ in range(3))
            radii = tuple(rng.uniform(0.125, 2.0) for _ in range(3))
            scale = (0.4, 1.5, 4.0, 32.0)[i % 4]
            pos = tuple(x + scale * e * rng.uniform(-1, 1) for x, e in zip(center, radii))
            cases.append((pos, rng.uniform(0.0625, 1.5), center, radii))
        for pos, ra, center, extents in cases:
            if kind == "sphere_sphere":
                gap = math.dist(pos, center) - (ra + extents[0])
                shape = extents[:1]
            else:
                d = [abs(a - b) - h for a, b, h in zip(pos, center, extents)]
                gap = math.hypot(*(max(0, x) for x in d)) + min(0, max(d)) - ra
                shape = extents
            row = " ".join([kind, *(format(x, ".17g") for x in (*pos, ra, *center, *shape))])
            yield kind, row, gap


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--engine", nargs=2, action="append", required=True,
                        metavar=("NAME", "EXECUTABLE"))
    parser.add_argument("--repetitions", type=int, default=200)
    parser.add_argument("--samples", type=int, default=5)
    parser.add_argument("--float32-engine", action="append", default=[], metavar="NAME",
                        help="Use binary32 tolerances for this named native adapter")
    parser.add_argument("--json", type=Path)
    args = parser.parse_args()
    if min(args.samples, args.repetitions) < 1:
        parser.error("samples and repetitions must be positive")
    if len({name for name, _ in args.engine}) != len(args.engine):
        parser.error("engine names must be distinct")
    if set(args.float32_engine) - {name for name, _ in args.engine}:
        parser.error("--float32-engine requires a matching --engine")
    fixtures = list(corpus())
    report = {"host": platform.platform(), "revision": os.environ.get("GITHUB_SHA"),
              "fixture_precision": "binary64", "timing_unit": "ns/query",
              "repetitions": args.repetitions, "groups": {}}
    for kind in ("sphere_sphere", "sphere_box"):
        rows = [(row, gap) for k, row, gap in fixtures if k == kind]
        payload = "".join(row + "\n" for row, _ in rows)
        group = {"cases": len(rows), "sha256": hashlib.sha256(payload.encode()).hexdigest(),
                 "engines": {}}
        report["groups"][kind] = group
        for sample in range(args.samples):
            shift = sample % len(args.engine)
            for name, exe in args.engine[shift:] + args.engine[:shift]:
                single = name in args.float32_engine
                abs_tol, rel_tol = (1e-5, 5e-7) if single else (1e-12, 1e-12)
                result = subprocess.run([exe, str(args.repetitions)], input=payload,
                                        text=True, capture_output=True, timeout=120)
                if result.returncode:
                    raise SystemExit(f"{name} failed with exit {result.returncode}: {result.stderr}")
                values = result.stdout.splitlines()
                if len(values) != len(rows):
                    raise SystemExit(f"{name} returned {len(values)} of {len(rows)} gaps")
                errors = []
                for raw, (case, expected) in zip(values, rows):
                    actual = float(raw)
                    # The oracle and adapters may add/subtract radii in different orders.
                    if not math.isclose(actual, expected, rel_tol=rel_tol, abs_tol=abs_tol):
                        raise SystemExit(f"{name}: {case}: expected {expected:.17g}, got {actual:.17g}")
                    errors.append(abs(actual - expected))
                found = re.search(r"(?:ns_per_query|ns/query)\s*[:=]\s*([\d.eE+\-]+)", result.stderr)
                if not found or not (0 < float(found[1]) < math.inf):
                    raise SystemExit(f"{name} missing a finite positive query time: {result.stderr}")
                data = group["engines"].setdefault(name, {
                    "precision": "binary32" if single else "binary64",
                    "absolute_tolerance_m": abs_tol, "relative_tolerance": rel_tol,
                    "times": [], "max_error_m": 0})
                data["times"].append(float(found[1]))
                data["max_error_m"] = max(data["max_error_m"], max(errors))
        for name, data in group["engines"].items():
            data["median"] = statistics.median(data["times"])
            print(f"{kind:14} {name:12} {len(rows):4} cases   {data['median']:10.2f} ns/query"
                  f"   max gap error {data['max_error_m']:.3g} m")
    if args.json:
        args.json.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")


if __name__ == "__main__":
    main()
