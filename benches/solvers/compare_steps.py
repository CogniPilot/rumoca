# SPDX-License-Identifier: Apache-2.0
"""Run the generated Modelica and Diffsol solvers on the same checkpoints."""

import argparse
import json
from pathlib import Path
import subprocess

MODELICA_METHODS = (
    "Dormand–Prince", "Tsitouras", "TR-BDF2", "ESDIRK34", "Rosenbrock2", "BDF", "NDF",
)
DIFFSOL_METHODS = ("bdf", "trbdf2", "esdirk34", "tsit45")


def measure(program, problem, method, name, tolerance, repeats):
    command = [str(program.resolve()), problem, method, tolerance, str(repeats)]
    try:
        run = subprocess.run(command, capture_output=True, text=True, timeout=60, check=True)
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
    parser.add_argument("--repeats", type=int, default=12)
    parser.add_argument("--tolerances", nargs="+", default=["1e-4", "1e-5", "1e-6", "1e-7", "1e-8"])
    args = parser.parse_args()
    programs = {"stiff": args.stiff, "oscillator": args.oscillator}
    results, failures = [], []
    for problem, program in programs.items():
        methods = [
            (program, str(index), name) for index, name in enumerate(MODELICA_METHODS, 1)
        ] + [
            (args.diffsol, method, f"Diffsol {method}") for method in DIFFSOL_METHODS
        ]
        for tolerance in args.tolerances:
            for executable, method, name in methods:
                row, failure = measure(executable, problem, method, name, tolerance, args.repeats)
                if failure is None:
                    results.append(row)
                else:
                    failures.append(failure)
    print(json.dumps({"results": results, "failures": failures}, indent=2))


if __name__ == "__main__":
    main()
