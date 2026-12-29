"""Compare production elementary functions and Modelica candidates on identical inputs."""

import argparse
import json
import math
from pathlib import Path
import platform
import statistics
import subprocess
import sys

import gmpy2 as mp
from cases import batch, number, reference


def execute(command, request=None):
    data = None if request is None else json.dumps(request)
    return json.loads(subprocess.check_output(command, input=data, text=True))


def same(a, b, width):
    return a == b or (math.isnan(number(a, width)) and math.isnan(number(b, width)))


def distance(actual, expected, width):
    if same(actual, expected, width):
        return 0
    a, b = number(actual, width), number(expected, width)
    # Check infinities, NaN, and the sign of zero independently of ULP error.
    if not math.isfinite(a) or not math.isfinite(b) or a == b == 0:
        return None
    sign = 1 << (width - 1)
    return abs(actual - expected) if (actual ^ expected) < sign else None


def ulp_budget(op, row):
    if op["variant"] == "IEEE":
        return 0
    # libm 0.2.16 src/math/tanh.rs documents a 2-ULP interval for the
    # negative-expm1 branch. Keep the measured errors visible in the table.
    if (op["name"], op["width"]) == ("tanh", 64) and 0.1 <= abs(number(row[0], 64)) <= 0.2554:
        return 2
    return 1


def assess(op, rows, native, wasm, baseline):
    width = op["width"]
    errors, exceptional, different, changed = [], [], [], []
    ref = reference(op, rows)
    for i, (a, b, truth) in enumerate(zip(native["values"], wasm, ref, strict=True)):
        if not same(a, int(b), width):
            different.append(i)
        if baseline is not None and not same(a, baseline[i], width):
            changed.append(i)
        ulp = distance(a, truth, width)
        if ulp is None:
            exceptional.append(i)
        else:
            errors.append((ulp, i))
    worst, index = max(errors)
    exact = sum(err == 0 for err, _ in errors)
    samples = [b/a for a, b in zip(native["ns"], native["host_ns"], strict=True)]
    over = [i for err, i in errors if err > ulp_budget(op, rows[i])]
    witnesses = sorted(set(exceptional[:3]+different[:3]+changed[:3]+over[:3]+[index]))
    return {
        **op, "cases": len(rows), "exact": exact, "max_ulp": worst,
        "special_errors": len(exceptional), "wasm_differences": len(different),
        "libm_differences": len(changed) if baseline is not None else None,
        "ns": native["ns"], "reference_ns": native["host_ns"],
        "median_ns": statistics.median(native["ns"]),
        "speedup": statistics.median(samples),
        "over_budget": len(over),
        "ok": not (over or exceptional or different or changed),
        "examples": [
            {"args": [hex(x) for x in rows[i][:op["arity"]]],
             "native": hex(native["values"][i]), "wasm": hex(int(wasm[i])),
             "mpfr": hex(ref[i]), "libm": hex(baseline[i]) if baseline is not None else None}
            for i in witnesses
        ],
    }


def summary(report):
    yield "## Elementary math"
    yield ""
    yield (f'{report["system"]}, {report["mpfr"]}, {report["rounds"]} rounds, '
           f'{report["repeats"]} passes over 1,024 inputs per sample.')
    yield ""
    yield ("Speedup compares Modelica with libm, and production functions with the host "
           "standard library. Values above 1 are faster. Wasm comparisons ignore NaN payloads.")
    yield ("The binary64 tanh implementation documents up to 2 ULP for absolute inputs "
           "between 0.1 and 0.2554. All other elementary samples allow at most 1 ULP.")
    yield ""
    yield "| Function | Bits | Source | MPFR exact | Max ULP | Special errors | Wasm differences | libm differences | ns/call | Speedup |"
    yield "|---|---:|---|---:|---:|---:|---:|---:|---:|---:|"
    for r in report["functions"]:
        delta = r["libm_differences"]
        yield (f'| {r["name"]} | {r["width"]} | {r["variant"]} | {r["exact"]}/{r["cases"]} '
               f'| {r["max_ulp"]} | {r["special_errors"]} | {r["wasm_differences"]} '
               f'| {delta if delta is not None else "—"} | {r["median_ns"]:.2f} | {r["speedup"]:.2f}× |')


def run(args):
    ops = execute([args.native, "--catalogue"])
    batches = [batch(op) for op in ops]
    native = execute([args.native], {"rounds": args.rounds, "repeats": args.repeats,
                                     "batches": batches})
    # JS numbers cannot carry all 64-bit integers. Use text on the wire both ways.
    checks = [[[str(b) for b in row] for row in data["check"]] for data in batches]
    wasm = execute(["node", Path(__file__).with_name("wasm.mjs"), args.wasm], checks)
    libm = {(op["name"], op["width"]): (data["check"], result["values"])
            for op, data, result in zip(ops, batches, native, strict=True)
            if op["variant"] == "libm"}
    results = []
    for op, data, result, guest in zip(ops, batches, native, wasm, strict=True):
        baseline = None
        if op["variant"] == "Modelica":
            inputs, baseline = libm[op["name"], op["width"]]
            if inputs != data["check"]:
                raise ValueError("different inputs in a paired comparison")
        results.append(assess(op, data["check"], result, guest, baseline))
    report = {
        "system": platform.platform(), "mpfr": mp.mpfr_version(),
        "rustc": subprocess.check_output(["rustc", "-Vv"], text=True),
        "node": subprocess.check_output(["node", "--version"], text=True).strip(),
        "rounds": args.rounds, "repeats": args.repeats, "functions": results,
    }
    args.output.mkdir(parents=True, exist_ok=True)
    (args.output / "results.json").write_text(json.dumps(report, indent=2)+"\n")
    text = "\n".join(summary(report))+"\n"
    (args.output / "summary.md").write_text(text, encoding="utf8")
    print(text)
    failed = [f'{r["name"]}/{r["width"]}/{r["variant"]}' for r in results if not r["ok"]]
    if failed:
        sys.exit("Elementary checks failed for " + ", ".join(failed))


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    for flag in ("native", "wasm", "output"):
        parser.add_argument("--"+flag, required=True, type=Path)
    parser.add_argument("--rounds", type=int, default=5)
    parser.add_argument("--repeats", type=int, default=128)
    run(parser.parse_args())
