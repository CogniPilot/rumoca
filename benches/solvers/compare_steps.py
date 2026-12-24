# SPDX-License-Identifier: Apache-2.0
"""Run Modelica and upstream solvers on the same checkpoints."""

import argparse
import json
from pathlib import Path
import subprocess

MODELICA_METHODS = (
    "Dormand–Prince", "Tsitouras", "TR-BDF2", "ESDIRK34", "Rosenbrock2", "BDF", "NDF",
)
DIFFSOL_METHODS = ("bdf", "trbdf2", "esdirk34", "tsit45")


def measure(command, problem, name, tolerance, repeats, timeout=60):
    try:
        run = subprocess.run([*command, tolerance, str(repeats)], capture_output=True, text=True,
                             timeout=timeout, check=True)
    except (subprocess.CalledProcessError, subprocess.TimeoutExpired) as error:
        diagnostic = error.stderr or str(error)
        if isinstance(diagnostic, bytes):
            diagnostic = diagnostic.decode(errors="replace")
        return None, {
            "problem": problem,
            "method": name,
            "rtol": float(tolerance),
            "diagnostic": diagnostic.strip(),
        }
    row = json.loads(run.stdout)
    row["method"] = name
    row["best_us"] = 1e6 * row["best_seconds"] / row["repeats"]
    row["worst_us"] = 1e6 * row["worst_seconds"] / row["repeats"]
    return row, None


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--stiff", type=Path, required=True)
    parser.add_argument("--oscillator", type=Path, required=True)
    parser.add_argument("--diffsol", type=Path, required=True)
    parser.add_argument("--julia", metavar="EXECUTABLE", help="include upstream OrdinaryDiffEq Tsit5")
    parser.add_argument("--repeats", type=int, default=12)
    parser.add_argument("--tolerances", nargs="+", default=["1e-4", "1e-5", "1e-6", "1e-7", "1e-8"])
    args = parser.parse_args()
    repo = Path(__file__).resolve().parents[2]
    programs = {"stiff": args.stiff, "oscillator": args.oscillator}
    results, failures = [], []
    for problem, program in programs.items():
        methods = [
            ([str(program.resolve()), problem, str(index)], name, 60)
            for index, name in enumerate(MODELICA_METHODS, 1)
        ] + [
            ([str(args.diffsol.resolve()), problem, method], f"Diffsol {method}", 60)
            for method in DIFFSOL_METHODS
        ]
        if args.julia:
            upstream = Path(__file__).with_name("tsit5_upstream.jl").resolve()
            julia = [args.julia, "--startup-file=no", f"--project={repo / 'infra/julia'}",
                     str(upstream), problem]
            methods.append((julia, "OrdinaryDiffEq Tsit5", 600))
        for tolerance in args.tolerances:
            for command, name, timeout in methods:
                row, failure = measure(command, problem, name, tolerance, args.repeats, timeout)
                if failure is None:
                    results.append(row)
                else:
                    failures.append(failure)
    print(json.dumps({"results": results, "failures": failures}, indent=2))


if __name__ == "__main__":
    main()
