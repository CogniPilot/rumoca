# SPDX-License-Identifier: Apache-2.0
"""Print a Markdown table of compare.py results, each Rumoca tool against Zephyr."""

import argparse
import json
from pathlib import Path

# Rumoca.CFD.VortexLattice regularizes its vortex cores, so its coefficients differ
# from Zephyr's by a fraction of a percent on these lattices.
TOLERANCE = 0.01


def ratio(rumoca, zephyr):
    if rumoca >= zephyr:
        return f"{rumoca / zephyr:.2f}× slower"
    return f"{zephyr / rumoca:.2f}× faster"


def relative(value, reference):
    return abs(value - reference) / abs(reference)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("results", type=Path, help="directory holding <tool>.json")
    args = parser.parse_args()
    tools = {path.stem: json.loads(path.read_text()) for path in sorted(args.results.glob("*.json"))}
    zephyr = {row["panels"]: row for row in tools.pop("zephyr", {"records": []})["records"]}
    failed = False
    for tool, data in tools.items():
        print(f"\n### {tool}\n")
        print("| Panels | Zephyr, ms | Rumoca, ms | Rumoca vs Zephyr | CL error | CDi error |")
        print("|---:|---:|---:|---|---:|---:|")
        for row in data["records"]:
            reference = zephyr.get(row["panels"])
            if "error" in row or reference is None or "error" in reference:
                print(f"| {row['panels']} | | | {row.get('error', 'no Zephyr result')} | | |")
                continue
            cl = relative(row["CL"], reference["CL"])
            cdi = relative(row["CDi"], reference["CDi"])
            failed |= cl > TOLERANCE or cdi > TOLERANCE
            print(f"| {row['panels']} | {reference['median_s'] * 1e3:.3f} "
                  f"| {row['median_s'] * 1e3:.3f} "
                  f"| {ratio(row['median_s'], reference['median_s'])} "
                  f"| {cl:.2%} | {cdi:.2%} |")
    if failed:
        raise SystemExit(f"a coefficient differs from Zephyr's by more than {TOLERANCE:.0%}")


if __name__ == "__main__":
    main()
