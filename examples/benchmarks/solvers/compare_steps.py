# SPDX-License-Identifier: Apache-2.0
"""Run Rumoca and reference methods on matched problems, checkpoints and tolerances."""

import argparse
from collections import defaultdict
import json
import math
from pathlib import Path
from statistics import median
import subprocess


# Order is the public method selector in SolverStepBench.mo. Diffsol's BDF uses
# the NDF modification, so expose both Modelica formulas next to that reference.
MODELICA_METHODS = (
    ("Dormand–Prince", None), ("Tsitouras", "tsit45"), ("TR-BDF2", "trbdf2"),
    ("ESDIRK34", "esdirk34"), ("Rosenbrock2", None), ("BDF", "bdf"), ("NDF", "bdf"),
)
COUNTERPARTS = {name: reference for name, reference in MODELICA_METHODS if reference}
COUNTERPARTS["Rumoca runtime BDF"] = "bdf"


def positive(value):
    number = float(value)
    if not 0 < number < math.inf:
        raise argparse.ArgumentTypeError("expected a finite, positive tolerance")
    return value


def measure(command, problem, name, identifier, tolerance, repeats, timeout=60):
    try:
        run = subprocess.run([*command, tolerance, str(repeats)], capture_output=True, text=True,
                             timeout=timeout, check=True)
        row = json.loads(run.stdout)
        if row["problem"] != problem or row["repeats"] != repeats or row["rtol"] != float(tolerance):
            raise ValueError("runner returned a mismatched problem, repeat count or tolerance")
        if row.get("method") != identifier:
            raise ValueError(f"expected method {identifier}, got {row.get('method')}")
        if not all(math.isfinite(v) for v in [*row["x"], row["max_error"], row["worst_seconds"]]):
            raise ValueError("nonfinite state, checkpoint error or time")
        width = int(problem.removeprefix("heat-")) if problem.startswith("heat-") else 2
        if (len(row["x"]) != width or row["max_error"] < 0 or row["steps"] < 1
                or not 0 < row["best_seconds"] <= row["worst_seconds"]):
            raise ValueError("invalid benchmark measurements")
    except (subprocess.SubprocessError, ValueError, KeyError, TypeError, OSError) as error:
        diagnostic = getattr(error, "stderr", None) or str(error)
        if isinstance(diagnostic, bytes):
            diagnostic = diagnostic.decode(errors="replace")
        return None, {
            "problem": problem, "method": name, "rtol": float(tolerance),
            "diagnostic": diagnostic.strip(),
        }
    row["method"] = name
    row["best_us"] = 1e6 * row["best_seconds"] / repeats
    row["worst_us"] = 1e6 * row["worst_seconds"] / repeats
    return row, None


def configurations(results, rounds):
    """Use every round for timing and require the error bound in every round."""
    groups = defaultdict(list)
    for row in results:
        groups[row["problem"], row["rtol"], row["method"]].append(row)
    for key, samples in groups.items():
        if len(samples) != rounds or len({s.get("round", 1) for s in samples}) != rounds:
            continue
        yield key, {
            "problem": key[0], "rtol": key[1], "method": key[2],
            "best_us": min(s["best_us"] for s in samples),
            "median_best_us": median(s["best_us"] for s in samples),
            "max_error": max(s["max_error"] for s in samples),
            "steps": median(s["steps"] for s in samples),
        }


def matched(results, rounds=1):
    rows = dict(configurations(results, rounds))
    for row in rows.values():
        method = COUNTERPARTS.get(row["method"])
        if method is None:
            continue
        reference = f"Diffsol {method}"
        other = rows.get((row["problem"], row["rtol"], reference))
        if other:
            yield {
                "problem": row["problem"], "rtol": row["rtol"],
                "method": row["method"], "reference": reference,
                "speedup": other["median_best_us"] / row["median_best_us"],
                "rumoca_us": row["median_best_us"], "reference_us": other["median_best_us"],
                "max_error": row["max_error"], "reference_max_error": other["max_error"],
                "steps": row["steps"], "reference_steps": other["steps"],
            }


def best_at_error(samples, bound):
    eligible = (row for row in samples if row["max_error"] <= bound)
    best = min(eligible, key=lambda row: row["median_best_us"], default=None)
    if best is None:
        return None
    return {key: best[key] for key in ("rtol", "max_error", "best_us", "median_best_us")}


def work_precision(results, bounds, rounds=1):
    """Compare measured solves meeting the same error budget, without interpolation."""
    samples = defaultdict(list)
    for _, row in configurations(results, rounds):
        samples[row["problem"], row["method"]].append(row)
    for problem, method in tuple(samples):
        if method not in COUNTERPARTS:
            continue
        reference = f"Diffsol {COUNTERPARTS[method]}"
        for bound in bounds:
            a = best_at_error(samples[problem, method], bound)
            b = best_at_error(samples[problem, reference], bound)
            yield {
                "problem": problem, "method": method, "reference": reference,
                "error_budget": bound, "rumoca_run": a, "reference_run": b,
                "speedup": b["median_best_us"] / a["median_best_us"] if a and b else None,
            }


def methods(args, problem, program):
    if program is not None:
        for index, (name, _) in enumerate(MODELICA_METHODS, 1):
            yield [str(program.resolve()), problem, str(index)], name, index, 60
    yield [str(args.runtime.resolve()), problem, "bdf"], "Rumoca runtime BDF", "Rumoca runtime bdf", 60
    references = dict.fromkeys(COUNTERPARTS.values()) if program is not None else ["bdf"]
    for method in references:
        yield [str(args.diffsol.resolve()), problem, method], f"Diffsol {method}", f"diffsol {method}", 60
    if args.julia:
        infra = Path(__file__).resolve().parents[3] / "infra"
        upstream = Path(__file__).with_name("tsit5_upstream.jl").resolve()
        yield [args.julia, "--startup-file=no", f"--project={infra / 'julia'}",
               str(upstream), problem], "OrdinaryDiffEq Tsit5", None, 600


def run_sweep(args):
    results, failures = [], []
    problems = ([(f"heat-{size}", None) for size in args.bdf_sizes] if args.bdf_sizes
                else [("stiff", args.stiff), ("oscillator", args.oscillator)])
    for problem, program in problems:
        runners = list(methods(args, problem, program))
        for tolerance in args.tolerances:
            for index in range(args.rounds):
                for command, name, identifier, timeout in runners:
                    row, error = measure(command, problem, name, identifier, tolerance,
                                         args.repeats, timeout)
                    if error is None:
                        results.append(row | {"round": index + 1})
                    else:
                        failures.append(error | {"round": index + 1})
                runners.reverse()
    return results, failures


def summary(comparisons):
    ratios = {method: [] for method in COUNTERPARTS}
    for pair in comparisons:
        if pair["speedup"] is not None:
            ratios[pair["method"]].append(pair["speedup"])
    return {
        method: {
            "faster": sum(ratio > 1 for ratio in values),
            "comparable": len(values),
            "median_speedup": median(values) if values else None,
        }
        for method, values in ratios.items()
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--stiff", type=Path)
    parser.add_argument("--oscillator", type=Path)
    parser.add_argument("--bdf-sizes", type=int, nargs="+", default=[],
                        help="compare BDF on heat equations with these state counts")
    for program in ["runtime", "diffsol"]:
        parser.add_argument(f"--{program}", type=Path, required=True)
    parser.add_argument("--julia", metavar="EXECUTABLE", help="include upstream OrdinaryDiffEq Tsit5")
    parser.add_argument("--repeats", type=int, default=12)
    parser.add_argument("--rounds", type=int, default=3,
                        help="independent rounds with alternating method order (default 3)")
    parser.add_argument("--tolerances", nargs="+", type=positive,
                        default=["1e-4", "1e-5", "1e-6", "1e-7", "1e-8"])
    args = parser.parse_args()
    if args.bdf_sizes:
        if args.stiff or args.oscillator or args.julia:
            parser.error("--bdf-sizes compares only runtime and Diffsol BDF")
        if min(args.bdf_sizes) < 2 or len(set(args.bdf_sizes)) != len(args.bdf_sizes):
            parser.error("heat equation sizes must be distinct integers of at least two")
    elif not args.stiff or not args.oscillator:
        parser.error("the method comparison requires --stiff and --oscillator")
    if args.repeats < 1 or args.rounds < 1:
        parser.error("positive repeat and round counts required")
    bounds = list(map(float, args.tolerances))
    if len(set(bounds)) != len(bounds):
        parser.error("tolerances must be distinct")
    results, failures = run_sweep(args)
    equal = list(matched(results, args.rounds))
    precision = list(work_precision(results, bounds, args.rounds))
    print(json.dumps({
        "rounds": args.rounds,
        "summary": {"comparisons": summary(equal), "work_precision": summary(precision)},
        "comparisons": equal,
        "work_precision": precision,
        "results": results,
        "failures": failures,
    }, indent=2, allow_nan=False))
    return int(bool(failures))


if __name__ == "__main__":
    raise SystemExit(main())
