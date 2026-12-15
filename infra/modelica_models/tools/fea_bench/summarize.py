# SPDX-License-Identifier: Apache-2.0
"""Summarize verified benchmark samples and emit the user-guide table."""

import json
from pathlib import Path
import statistics
import sys

EI = 70e9 * 3.33333333333e-9
REFERENCE = (0.1 * 2**3 / (3 * EI), 0.1 * 2**2 / (2 * EI), -0.2)


def interval(values, digits):
    median = statistics.median(values)
    return f"{median:.{digits}f} ({min(values):.{digits}f}–{max(values):.{digits}f})"


def samples(rows, tool, mesh, phase):
    return [row for row in rows if (row["tool"], row["elements"], row["phase"]) == (tool, mesh, phase)]


def timing(rows, tool, mesh, phase):
    units = 1e9 if phase == "cold" else 1e6
    values = [row["elapsed_ns"] / units for row in samples(rows, tool, mesh, phase)]
    return interval(values, 2 if phase == "cold" else 3)


def main():
    file = Path(sys.argv[1])
    rows = [json.loads(line) for line in file.read_text().splitlines()]
    if samples(rows, "scenario", 32, "cold"):
        print("| ACA01 n32 startup path | Median (min–max), s | OpenJFEM median / path median |")
        print("|---|---:|---:|")
        julia = statistics.median(row["elapsed_ns"] for row in samples(rows, "openjfem", 32, "cold"))
        for tool, label in (("rumoca", "Rumoca first-result session"),
                            ("openjfem", "Julia / OpenJFEM first result"),
                            ("scenario", "Rumoca scenario through CSV readback")):
            values = [row["elapsed_ns"] / 1e9 for row in samples(rows, tool, 32, "cold")]
            ratio = julia / (statistics.median(values) * 1e9)
            print(f"| {label} | {interval(values, 3)} | {ratio:.2f}× |")
        return
    meshes = sorted({row["elements"] for row in rows})
    print("| Elements | Rumoca cold, s | OpenJFEM cold, s | Rumoca load update, ms | OpenJFEM load update, ms |")
    print("|---:|---:|---:|---:|---:|")
    for mesh in meshes:
        cells = [timing(rows, tool, mesh, phase)
                 for phase in ("cold", "warm") for tool in ("rumoca", "openjfem")]
        print("|", mesh, "|", " | ".join(cells), "|")
    print()
    print("| Elements | Tool | Tip Y (m) | Tip Rz (rad) | Root Rz reaction (N·m) | Signed error Y (m) | Signed error Rz (rad) | Signed error reaction (N·m) |")
    print("|---:|---|---:|---:|---:|---:|---:|---:|")
    for mesh in meshes:
        for tool in ("rumoca", "openjfem"):
            values = samples(rows, tool, mesh, "cold")[0]["common_values"]
            errors = [value - ref for value, ref in zip(values, REFERENCE, strict=True)]
            numbers = [f"{value:+.12e}" for value in values + errors]
            print("|", mesh, "|", tool, "|", " | ".join(numbers), "|")
    print()
    print("| Elements | OpenJFEM cold parse and model build (s) | OpenJFEM warm assembly (ms) | OpenJFEM warm static solve and recovery (ms) |")
    print("|---:|---:|---:|---:|")
    for mesh in meshes:
        cold = samples(rows, "openjfem", mesh, "cold")
        warm = samples(rows, "openjfem", mesh, "warm")
        parse = [row["reply"]["parse_seconds"] for row in cold]
        assembly = [1e3 * row["reply"]["solve_seconds"]["assembly_K"] for row in warm]
        case = [1e3 * row["reply"]["case_seconds"] for row in warm]
        cells = [interval(parse, 2), interval(assembly, 3), interval(case, 3)]
        print("|", mesh, "|", " | ".join(cells), "|")


if __name__ == "__main__":
    main()
