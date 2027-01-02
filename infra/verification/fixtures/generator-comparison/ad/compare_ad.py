"""Compile and check a combined binary32 primal, Jacobian, JVP and VJP."""

import argparse
import itertools
import json
import math
import os
import platform
import re
import shutil
import struct
import subprocess
import sys
import time
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
sys.path.insert(0, str(HERE.parents[2]))

import compare
import metrics
import replay_efmu
from ad import generators, oracle, rotation
from compare import ARM, COMMON, digest, run

REPEATS, BATCH = 16, 256
OPTIONAL = ["casadi-mx", "casadi-sx", "symforce"]


# Per-step ceilings in bytes for the pinned Arm compiler. Timing never gates.
LIMITS = {
    "rumoca": (1500, 512, 240, 864),
    "analytic": (240, 0, 8, 96),
    "casadi-mx": (512, 0, 240, 336),
    "casadi-sx": (300, 0, 80, 176),
    "symforce": (400, 0, 168, 264),
}
AXES = ("flash", "scratch", "stack", "peak_ram")


def check_destinations(plan, source, shared, method="dostep"):
    """Pin the four MatchedAD output slots and row-major method stores."""
    if not shared:
        if plan is not None:
            raise ValueError("portable MatchedAD unexpectedly uses a terminal plan")
        return
    if not plan or plan["direct"] != [3, 4, 5, 6] or plan["normal_status"] != 0:
        raise ValueError("missing MatchedAD direct outputs or wrong terminal status")
    outputs = [("y", (2,)), ("J", (2, 3)), ("tangent", (2,)), ("pullback", (3,))]
    expected, stores = [], []
    for slot, (name, shape) in enumerate(outputs, 3):
        for indices in itertools.product(*map(range, shape)):
            expected.append({"slot": slot, "indices": list(indices)})
            stores.append(name + "".join(f"[{i}]" for i in indices))
    cells = [a["cell"] for a in plan["operations"] if isinstance(a, dict)]
    if cells != expected:
        raise ValueError("wrong MatchedAD terminal cell order or coverage")
    if not plan.get("scratch_free"):
        raise ValueError(f"MatchedAD {method} still requires a frame")
    body = source.partition(f"void MatchedAD_{method}(")[2].partition("\n}")[0]
    body = re.sub(r"/\*.*?\*/", "", body, flags=re.DOTALL)
    if (
        re.findall(r"self->(\w+(?:\[\d+\])+)\s*=", body) != stores
        or re.findall(r"self->rumoca_galec_error_signal_status\s*=\s*([^;]+);", body)
        != ["0u"]
        or "ctx->" in body
        or "rumoca_galec_scratch" in body
        or "memcpy(" in body
    ):
        raise ValueError(f"MatchedAD {method} did not render the terminal plan")


def margins(generator, arm):
    measured = (
        arm["linked_step_bytes"]["flash"],
        arm["caller_storage"]["scratch_bytes"],
        arm["stack_bound_bytes"],
        arm["peak_ram_bound_bytes"],
    )
    headroom = {}
    for key, limit, actual in zip(AXES, LIMITS[generator], measured, strict=True):
        if actual is None or not 0 <= actual <= limit:
            raise ValueError(
                f"{generator} {key} measured {actual}, limit {limit} bytes"
            )
        headroom[key] = limit - actual
    return headroom


def sources(generator, args):
    if generator == "rumoca":
        # Keep the exact public AD synthesis artifact consumed by the C target.
        Path("source").mkdir()
        Path("expanded").mkdir()
        shutil.copyfile(HERE / "MatchedAD.mo", "source/MatchedAD.mo")
        command = [args.rumoca_binary, "compile"]
        options = ["--model", "MatchedAD", "--cache-dir", "cache"]
        run(
            *command,
            "source/MatchedAD.mo",
            *options,
            "--emit-standard-modelica",
            "-o",
            "expanded/MatchedAD.mo",
        )
        run(
            *command,
            "expanded/MatchedAD.mo",
            *options,
            "--target",
            "galec-production",
            *(["--inline-policy", "all"] if args.share_calls else []),
            "-o",
            "product",
        )
        return sorted(Path("product").rglob("*.c"))
    if generator == "analytic":
        return [HERE / "analytic.c"]
    if generator in ("casadi-sx", "casadi-mx"):
        return generators.casadi(generator == "casadi-mx")
    return generators.symforce_cpp()


def storage(arm, includes):
    run(
        arm / "arm-none-eabi-gcc",
        *ARM,
        "-std=c99",
        "-Os",
        *includes,
        "-DMEASURE_STORAGE",
        "-c",
        HERE / "driver.c",
        "-o",
        "probe.o",
    )
    listing = run(arm / "arm-none-eabi-nm", "-S", "-t", "d", "probe.o")
    sizes = {
        f[3]: int(f[1])
        for line in listing.splitlines()
        if len(f := line.split()) == 4 and f[2] == "B"
    }
    state, scratch, io = (
        sizes["state_bytes"],
        sizes.get("scratch_bytes", 0),
        (8 + 13) * 4,
    )
    if scratch > state - io or (scratch > 0) != ("-DRUMOCA" in includes):
        raise ValueError("inconsistent joint step storage")
    return {
        "instance_including_scratch_bytes": state,
        "io_bytes": io,
        "scratch_bytes": scratch,
        "persistent_excluding_io_bytes": state - io - scratch,
        "pointer_table_bytes": 0,
    }


def target(arm, objects, entry, includes):
    start = time.perf_counter()
    run(
        arm / "arm-none-eabi-gcc",
        *ARM,
        "-nostartfiles",
        "-Wl,--gc-sections,-e," + entry,
        "-Wl,-Map=step.map",
        *objects,
        "-lm",
        "-lc",
        "-lgcc",
        "-o",
        "step.elf",
    )
    link = time.perf_counter() - start
    names = [
        line.split()[-1]
        for line in run(
            arm / "arm-none-eabi-nm", "--defined-only", "step.elf"
        ).splitlines()
    ]
    if entry not in names:
        raise ValueError("missing joint step")
    linked = compare.size(arm, ["step.elf"])
    parts = metrics.sections(run(arm / "arm-none-eabi-size", "-A", "step.elf"), linked)
    metrics.check_link_map(Path("step.map").read_text(), entry, parts)
    memory = storage(arm, includes)
    stack = metrics.stack_analysis(run, arm, objects, names)
    stack = metrics.linked_step_stack(run, arm, objects, names, stack)
    if stack["linked_allocation_symbols"] or stack["stack_bound_bytes"] is None:
        raise ValueError(f"unbounded joint step: {stack}")
    return {
        "link_seconds": link,
        "step_sha256": digest("step.elf"),
        "map_sha256": digest("step.map"),
        "linked_step_bytes": linked | parts,
        "object_bytes": compare.size(arm, objects),
        "caller_storage": memory,
        **stack,
        **metrics.ram_usage(memory, linked, stack["stack_bound_bytes"]),
        "target_cycles": None,
    }


def check_probe(generator, probe, recovery, stats):
    """Check the fixed NaN input and the following all-positive-zero case."""
    # For x=(NaN,1,2), d=(3,4,5), w=(6,7), the expanded tangent
    # includes x[0]*0 in columns 0 and 2. Both columns then feed the VJP.
    nan = math.nan
    if generator == "rumoca":
        expected = (nan, nan, nan, nan, nan, -1, 2, 1, nan, 10, nan, nan, nan)
    elif generator in ("analytic", "casadi-mx", "casadi-sx", "symforce"):
        expected = (nan, nan, 1, nan, 1, -1, 2, 1, nan, 10, -1, nan, 13)
    else:
        raise ValueError(f"unknown probe semantics for {generator}")
    if len(probe) != 52 or stats["status"] != 0:
        raise ValueError(f"{generator} missing probe or unexpected status: {stats}")
    affected = []
    values = struct.unpack("<13f", probe)
    for i, (actual, want) in enumerate(zip(values, expected, strict=True)):
        if math.isnan(want) and math.isnan(actual):
            affected.append(i)
        elif actual != want:
            raise ValueError(f"{generator} NaN probe output {i}: {actual} vs {want}")
    if stats["nonfinite_outputs"] != len(affected):
        raise ValueError(f"{generator} inconsistent nonfinite count")
    # Compare bytes so that a changed sign of zero also fails.
    if recovery != struct.pack("<13f", 0, 0, 0, 0, 1, -1, 0, 0, 0, 0, 0, 0, 0):
        raise ValueError(f"{generator} incorrect zero-input recovery")
    stats["nonfinite_output_indices"] = affected
    stats["zero_recovery_bit_exact"] = True


def execute(generator, objects, includes):
    run(
        "gcc",
        *COMMON,
        "-std=c99",
        *includes,
        f"-DCASES={oracle.CASES}",
        f"-DREPEATS={REPEATS}",
        f"-DBATCH={BATCH}",
        HERE / "driver.c",
        *objects,
        "-lm",
        "-o",
        "benchmark",
    )
    path = Path("ns_per_call.txt")
    with path.open("w") as timings:
        data = subprocess.check_output(
            ["./benchmark"], input=oracle.stream(), stderr=timings
        )
    probe, data = data[:52], data[52:]
    Path("nan.bin").write_bytes(probe)
    Path("outputs.bin").write_bytes(data)
    timing = metrics.timings(path.read_text().splitlines(), oracle.CASES * REPEATS)
    timing["timed_steps"] *= BATCH
    check_probe(generator, probe, data[:52], timing["nan_probe"])
    timing["nan_probe"]["sha256"] = digest("nan.bin")
    return {
        **timing,
        "max_absolute_errors": oracle.check(data),
        "outputs_sha256": digest("outputs.bin"),
    }


def measure(generator, args):
    start = time.perf_counter()
    units = sources(generator, args)
    elapsed = time.perf_counter() - start
    headers = sorted(Path(".").rglob("*.h"))
    includes = ["-I."] + ["-I" + str(h.parent) for h in headers]
    files = units + headers
    entry = "step"
    solve = None
    if generator == "rumoca":
        solve = compare.solve_digest(files)
        includes.append("-DRUMOCA")
        entry = "MatchedAD_dostep"
        files.extend([Path("expanded/MatchedAD.mo"), *Path("product").rglob("*.alg")])
    result = {
        "codegen_seconds": elapsed if generator != "analytic" else None,
        "solve_blake3": solve,
        "sources": {str(p): digest(p) for p in files},
    }
    for key, arm in (("arm", args.arm_toolchain / "bin"), ("host", None)):
        start = time.perf_counter()
        objects = compare.build(units, arm, args.eigen, includes)
        build = time.perf_counter() - start
        values = (
            target(arm, objects, entry, includes)
            if arm
            else execute(generator, objects, includes)
        )
        result[key] = values | {
            "compile_seconds": build,
            "object_sha256": {p: digest(p) for p in objects},
        }
    host = result["host"]
    if generator in ("symforce", "analytic"):
        host["nan_probe"]["status"] = None
    host["status_channel"] = {
        "rumoca": "ErrorSignalStatus",
        "analytic": None,
        "symforce": None,
    }.get(generator, "CasADi return code")
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for key in ("output", "rumoca-binary", "arm-toolchain"):
        parser.add_argument("--" + key, required=True, type=lambda p: Path(p).resolve())
    parser.add_argument("--smoke", action="store_true")
    parser.add_argument("--share-calls", action="store_true")
    args = parser.parse_args()
    args.output.mkdir(parents=True)
    os.chdir(args.output)
    report = {
        "passed": False,
        "inline_policy": "all" if args.share_calls else "none",
        "requested": ["rumoca", "analytic"] + ([] if args.smoke else OPTIONAL),
        "excluded_by_smoke": OPTIONAL if args.smoke else [],
        "results": {},
        "limits_bytes": {k: dict(zip(AXES, v, strict=True)) for k, v in LIMITS.items()},
        "nonfinite_scope": "Generator-specific NaN outputs and status checked, followed by bit-exact zero recovery. No rollback branch exercised.",
        "allocation": "Linked allocator symbols rejected. CasADi pointer tables and work arrays included in the static stack bound.",
        "operation": "Joint 3 to 2 bilinear map, 2x3 Jacobian row-major, JVP and VJP in one step",
        "methods": {
            "rumoca": "SPEC_0051 source AD. Forward tangent columns for Jacobian and VJP contraction, seeded tangent for JVP.",
            "analytic": "Independent closed-form C",
            "casadi": "jacobian and jtimes with forward and reverse flags",
            "symforce": "symbolic Jacobian and two contractions",
        },
        "scope": "Host numerical checks and timing only. Cortex-M7 FPv5-D16 hard-float linked size and static stack bounds. No device timing.",
        "arithmetic": "binary32, no contraction or fast math",
        "oracle": "Quadratic central differences at unit displacement. First 32 dyadic cases exact, remaining component tolerance scaled by max(1, abs(expected)).",
        "scaled_limit": oracle.LIMIT,
        "cases": oracle.CASES,
        "input_sha256": None,
        "clock": "Host ns per call from warm batches. One warmup call per case.",
        "batches_per_case": REPEATS,
        "steps_per_batch": BATCH,
        "common_options": COMMON,
        "arm_options": ARM,
        "cxx_options": compare.CXX,
        "host": platform.platform(),
        "cpu": next(
            (
                s.split(":", 1)[1].strip()
                for s in Path("/proc/cpuinfo").read_text().splitlines()
                if s.startswith("model name") and ":" in s
            ),
            platform.machine(),
        ),
    }
    path = args.output / "report.json"
    print("Derivative comparison report", path, flush=True)
    try:
        report["repository_commit"] = run(
            "git", "-C", HERE, "rev-parse", "HEAD"
        ).strip()
        report["repository_dirty"] = bool(
            run("git", "-C", HERE, "status", "--porcelain")
        )
        Path("inputs.bin").write_bytes(oracle.stream())
        report["input_sha256"] = digest("inputs.bin")
        arm = args.arm_toolchain / "bin"
        report["compilers"] = [
            run(c, "--version").splitlines()[0]
            for c in [
                "gcc",
                "g++",
                arm / "arm-none-eabi-gcc",
                arm / "arm-none-eabi-g++",
            ]
        ]
        if sys.byteorder != "little" or any(
            "15.2.rel1" not in s.lower() for s in report["compilers"][2:]
        ):
            raise ValueError("expected little endian and Arm GNU 15.2.Rel1")
        report["host_target"] = run("gcc", "-dumpmachine").strip()
        report["arm_target"] = run(arm / "arm-none-eabi-gcc", "-dumpmachine").strip()
        report["sha256"] = {
            p.name: digest(p)
            for p in [
                args.rumoca_binary,
                HERE.parent / "requirements.txt",
                HERE.parent / "compare.py",
                HERE.parent / "metrics.py",
                Path(replay_efmu.__file__),
                *sorted(HERE.glob("*.*")),
            ]
            if p.is_file()
        }
        report["dependencies"] = compare.dependencies(args)
        for generator in report["requested"]:
            print("Measuring", generator, flush=True)
            folder = args.output / generator
            folder.mkdir()
            os.chdir(folder)
            result = measure(generator, args)
            if generator == "rumoca":
                archive = Path("product/MatchedAD.efmu")
                receipt, files = replay_efmu.package(archive)
                if receipt["solve_blake3"] != result["solve_blake3"]:
                    raise ValueError("MatchedAD receipt and C Solve digests differ")
                source = files["ProductionCode/MatchedAD.c"].decode()
                check_destinations(
                    receipt["schedule"]["terminal_plan"], source, args.share_calls
                )
                check_destinations(
                    receipt["schedule"]["terminal_initialization_plan"],
                    source,
                    args.share_calls,
                    "initialize_states_and_outputs",
                )
                if (
                    args.share_calls
                    and result["arm"]["caller_storage"]["scratch_bytes"] > 28
                ):
                    raise ValueError("unexpected MatchedAD lifecycle scratch size")
                result["schedule_sha256"] = receipt["schedule_sha256"]
                result["receipt_sha256"] = digest(
                    archive.with_suffix(".efmu.evidence.json")
                )
                marker = re.search(r"static call representatives: ([0-9,]+)", source)
                entries = [int(v) for v in marker[1].split(",")] if marker else []
                expected = [0, 1, 2, 3, 4, 5, 6, 7, 2, 3, 4] if args.share_calls else []
                if entries != expected:
                    raise ValueError(
                        f"wrong static call schedule {entries}, expected {expected}"
                    )
                report["representatives"] = entries
            report["results"][generator] = result
            result["headroom_bytes"] = margins(generator, result["arm"])
            print(
                "Arm flash B, Arm peak RAM B, host median ns, maximum absolute errors",
                result["arm"]["linked_step_bytes"]["flash"],
                result["arm"]["peak_ram_bound_bytes"],
                result["host"]["wall_ns"]["median"],
                result["host"]["max_absolute_errors"],
                flush=True,
            )
        baseline = (args.output / "analytic/outputs.bin").read_bytes()
        for generator, result in report["results"].items():
            data = (args.output / generator / "outputs.bin").read_bytes()
            result["host"]["vs_analytic"] = compare.compare(data, baseline, 13)
        if not args.smoke:
            report["rotation"] = rotation.compare_rounds(
                args.output, report["requested"], oracle.CASES * REPEATS
            )
        report["passed"] = True
    except Exception as error:
        report["error"] = str(error)
        raise
    finally:
        report["unmeasured"] = [
            k for k in report["requested"] if k not in report["results"]
        ]
        path.write_text(json.dumps(report, indent=2) + "\n")


if __name__ == "__main__":
    main()
