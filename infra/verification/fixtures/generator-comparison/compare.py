"""Rebuild and measure the covariance kernels. Never update the historical CI budget."""

import argparse
import hashlib
import importlib.metadata
import json
import math
import os
import platform
import re
import statistics
import struct
import subprocess
import sys
import tempfile
import time
from pathlib import Path

import battery
import budgets
import metrics
from generate import HERE, reference

BUDGET = HERE.parents[1] / "embedded-budget.json"
FIXTURE = HERE / "GeneratorComparison/package.mo"
CASES = 64
REPEATS = 128
SCALED_ERROR_LIMIT = 8 * 2**-23
ARM = ["-mcpu=cortex-m7", "-mfpu=fpv5-d16", "-mfloat-abi=hard"]
COMMON = [
    "-Os",
    "-ffunction-sections",
    "-ffp-contract=off",
    "-fno-fast-math",
    "-fstack-usage",
]
CXX = ["-std=c++17", "-fno-exceptions", "-fno-rtti", "-DEIGEN_NO_DEBUG"]


def digest(path):
    with Path(path).open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def pins():
    entries = json.loads(BUDGET.read_text())["entries"]
    (row,) = [
        e
        for e in entries
        if e["id"] == "generator-comparison/discrete-process-covariance"
    ]
    if digest(FIXTURE) != row["comparison"]["fixture_sha256"]:
        raise ValueError("changed equations")
    if digest(HERE / "parity.c") != row["parity"]["driver_sha256"]:
        raise ValueError("changed input generator")
    return row


def compare(actual, expected, width=225):
    if len(actual) != CASES * width * 4 or len(expected) != len(actual):
        raise ValueError("expected 64 complete binary32 matrices or scalars")
    values = list(struct.iter_unpack("<f", actual))
    baseline = list(struct.iter_unpack("<f", expected))
    if not all(math.isfinite(x) for (x,) in values + baseline):
        raise ValueError("non-finite result")
    differences = [abs(a - b) for (a,), (b,) in zip(values, baseline, strict=True)]
    mismatches = sum(
        actual[i : i + 4] != expected[i : i + 4] for i in range(0, len(actual), 4)
    )
    # Scale each matrix independently so one large result cannot mask a
    # bad case. Avoid overflowing a binary32 relative error near zero.
    scaled = []
    for start in range(0, len(differences), width):
        norm = max(abs(b) for (b,) in baseline[start : start + width])
        scaled.append(max(differences[start : start + width]) / max(norm, 2**-126))
    return {
        "max_case_scaled_error": max(scaled),
        "bit_mismatches": mismatches,
        "max_absolute_error": max(differences),
        "rms_error": math.sqrt(statistics.mean(d * d for d in differences)),
    }


def run(*args):
    command = list(map(str, args))
    with Path("commands.jsonl").open("a") as stream:
        print(json.dumps(command), file=stream)
    return subprocess.check_output(command, text=True)


def sources(generator, args, row):
    if generator == "rumoca":
        run(
            args.rumoca,
            "compile",
            row.get("fixture", FIXTURE),
            "--model",
            row["model"],
            "--target",
            row["target"],
            "--source-root",
            HERE,
            "--cache-dir",
            "cache",
            "-o",
            "product",
        )
        return row["model"].split(".")[-1] + "_dostep", sorted(
            Path("product").rglob("*.c")
        )
    if "battery" in row:
        return battery.reference(generator, row["battery"])
    name = reference(generator)
    return name, [Path("sf_inst.cc" if generator == "symforce" else name + ".c")]


def build(units, arm, eigen, includes):
    objects = []
    for index, source in enumerate(units):
        is_cpp = source.suffix == ".cc"
        mode = [*CXX, "-I", eigen] if is_cpp else ["-std=c99"]
        compiler = "g++" if is_cpp else "gcc"
        obj = f"{'arm' if arm else 'host'}{index}.o"
        if arm:
            compiler = arm / ("arm-none-eabi-" + compiler)
        run(
            compiler,
            *COMMON,
            *mode,
            *(ARM if arm else []),
            *includes,
            "-c",
            source,
            "-o",
            obj,
        )
        objects.append(obj)
    return objects


def size(arm, paths):
    lines = run(arm / "arm-none-eabi-size", *paths).splitlines()[1:]
    if len(lines) != len(paths):
        raise ValueError("incomplete object size report")
    rows = [list(map(int, line.split()[:3])) for line in lines]
    text, data, bss = map(sum, zip(*rows, strict=True))
    return {"text": text, "data": data, "bss": bss, "flash": text + data}


def storage(arm, includes, kernel=None):
    run(
        arm / "arm-none-eabi-gcc",
        "-std=c99",
        "-Os",
        *ARM,
        *includes,
        "-c",
        "-DMEASURE_STORAGE",
        HERE / ("battery_driver.c" if kernel else "probe.c"),
        "-o",
        "probe.o",
    )
    listing = run(arm / "arm-none-eabi-nm", "-S", "-t", "d", "probe.o")
    sizes = {
        fields[3]: int(fields[1])
        for line in listing.splitlines()
        if len(fields := line.split()) == 4 and fields[2] == "B"
    }

    scratch = sizes.get("scratch_bytes", 0)
    state = sizes.get("state_bytes")
    io = sizes["io_bytes"]
    if io != 4 * (battery.WIDTH[kernel] + 1 if kernel else 775):
        raise ValueError("inconsistent binary32 I/O storage")
    if state is not None and not 0 < scratch <= state - io:
        raise ValueError("invalid state or scratch measurement")
    return {
        "instance_including_scratch_bytes": state,
        "persistent_excluding_io_bytes": state - scratch - io if state else 0,
        "io_bytes": io,
        "scratch_bytes": scratch,
        "pointer_table_bytes": sizes.get("pointer_table_bytes", 0),
    }


def measure_target(arm, objects, entry, includes, kernel=None):
    start = time.perf_counter()
    # Retain just the callable step and its dependencies for every generator.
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
    link_seconds = time.perf_counter() - start
    symbols = run(arm / "arm-none-eabi-nm", "--defined-only", "step.elf")
    names = [s.split()[-1] for s in symbols.splitlines()]
    if entry not in names:
        raise ValueError(f"missing linked step {entry}")
    linked = size(arm, ["step.elf"])
    parts = metrics.sections(run(arm / "arm-none-eabi-size", "-A", "step.elf"), linked)
    metrics.check_link_map(Path("step.map").read_text(), entry, parts)
    memory = storage(arm, includes, kernel)
    stack = metrics.stack_analysis(run, arm, objects, names)
    return {
        "link_seconds": link_seconds,
        "object_bytes": size(arm, objects),
        "linked_step_bytes": linked | parts,
        "step_sha256": digest("step.elf"),
        "step_map_sha256": digest("step.map"),
        "caller_storage": memory,
        **stack,
        **metrics.ram_usage(memory, linked, stack["stack_bound_bytes"]),
        "target_cycles": None,
    }


def execute(objects, includes, kernel=None):
    run(
        "gcc",
        *COMMON,
        "-std=c99",
        *includes,
        f"-DREPEATS={REPEATS}",
        HERE / ("battery_driver.c" if kernel else "benchmark.c"),
        *objects,
        "-lm",
        "-o",
        "benchmark",
    )
    with Path("ns_per_call.txt").open("w") as timings:
        output = subprocess.check_output(
            ["./benchmark"],
            stderr=timings,
            input=battery.input_stream(kernel) if kernel else None,
        )
    Path("outputs.bin").write_bytes(output)
    samples = Path("ns_per_call.txt").read_text().splitlines()
    return {
        **metrics.timings(samples, CASES * REPEATS),
        "outputs_sha256": digest("outputs.bin"),
    }


def solve_digest(files):
    digests = [
        (path.suffix, value)
        for path in files
        for value in re.findall(
            r"Solve program digest \(BLAKE3\): ([a-f0-9]{64})\b", path.read_text()
        )
    ]
    if (
        len(digests) != 2
        or {s for s, _ in digests} != {".h", ".c"}
        or digests[0][1] != digests[1][1]
    ):
        raise ValueError("missing or inconsistent Solve digest in C and header")
    return digests[0][1]


def measure(generator, args, row):
    print("Measuring", generator, flush=True)
    start = time.perf_counter()
    entry, units = sources(generator, args, row)
    elapsed = time.perf_counter() - start
    headers = sorted(Path("product" if generator == "rumoca" else ".").rglob("*.h"))
    if not units or (not headers and (generator == "rumoca" or "battery" not in row)):
        raise ValueError("missing generated sources")
    includes = ["-I" + str(d) for d in sorted({h.parent for h in headers} | {HERE})]
    kernel = row.get("battery")
    if kernel:
        includes.extend(battery.flags(generator, kernel))
    arm = args.arm_toolchain / "bin"
    start = time.perf_counter()
    objects = build(units, arm, args.eigen, includes)
    compile_seconds = time.perf_counter() - start
    target = measure_target(arm, objects, entry, includes, kernel)
    target["compile_seconds"] = compile_seconds
    target["object_sha256"] = {obj: digest(obj) for obj in objects}
    start = time.perf_counter()
    host_objects = build(units, None, args.eigen, includes)
    compile_seconds = time.perf_counter() - start
    host = execute(host_objects, includes, kernel)
    if kernel:
        host["timing_samples"] = host.pop("timed_steps")
        host["timed_steps"] = host["timing_samples"] * battery.BATCH
    host["compile_seconds"] = compile_seconds
    if generator in ("loop", "symforce", "sympy"):
        host["nan_probe"]["status"] = None
    return {
        "codegen_seconds": elapsed if generator != "loop" else None,
        "solve_blake3": solve_digest(units + headers)
        if generator == "rumoca"
        else None,
        "sources": {str(p): digest(p) for p in units + headers},
        "arm": target,
        "host": host,
        "status_channel": {
            "rumoca": "ErrorSignalStatus",
            "loop": None,
            "symforce": None,
            "sympy": None,
        }.get(generator, "CasADi return code"),
    }


def dependencies(args):
    args.eigen = None
    if args.smoke:
        return {}
    lock = (HERE / "requirements.txt").read_text().splitlines()
    # SymForce launches the formatter as a subprocess.
    os.environ["PATH"] = (
        str(Path(sys.executable).parent) + os.pathsep + os.environ["PATH"]
    )
    versions, errors = {}, []
    for line in lock:
        if not line or line.startswith("#"):
            continue
        name, expected = line.split()[0].split("==")
        try:
            versions[name] = importlib.metadata.version(name)
        except importlib.metadata.PackageNotFoundError:
            versions[name] = "missing"
        if versions[name] != expected:
            errors.append(f"{name} expected {expected}, got {versions[name]}")
    if errors:
        raise ValueError("full comparison unavailable: " + ", ".join(errors))
    args.eigen = importlib.metadata.distribution("cmeel-eigen").locate_file(
        "cmeel.prefix/include/eigen3"
    )
    return versions


def setup(args):
    if sys.byteorder != "little":
        raise ValueError("the byte-level fixture requires little endian")
    arm = args.arm_toolchain / "bin"
    tools = ["gcc", "g++", arm / "arm-none-eabi-gcc", arm / "arm-none-eabi-g++"]
    compilers = [run(tool, "--version").splitlines()[0] for tool in tools]
    if not all("15.2.rel1" in c.lower() for c in compilers[2:]):
        raise ValueError(f"wrong Arm toolchain: {compilers}")
    cpuinfo = Path("/proc/cpuinfo")
    cpu = (
        next(
            (
                line.split(":", 1)[1].strip()
                for line in cpuinfo.read_text().splitlines()
                if line.startswith("model name")
            ),
            None,
        )
        if cpuinfo.exists()
        else platform.processor()
    )
    return {
        "compilers": compilers,
        "arm_target": run(arm / "arm-none-eabi-gcc", "-dumpmachine").strip(),
        "host_target": run("gcc", "-dumpmachine").strip(),
        "arm_options": ARM,
        "common_options": COMMON,
        "cxx_options": CXX,
        "c_options": ["-std=c99"],
        "warmup_per_case": 1,
        "primal_only": "The bounded fixture declares no derivative outputs.",
        "timer": "Per-step CLOCK_MONOTONIC and CLOCK_PROCESS_CPUTIME_ID, timer overhead included.",
        "allocation_policy": "Reject linked allocator symbols. No dynamic heap instrumentation.",
        "dependencies": dependencies(args),
        "host": platform.platform(),
        "cpu": cpu,
        "python": platform.python_version(),
        "rumoca_sha256": digest(args.rumoca),
        "fixture_sha256": digest(FIXTURE),
        "parity_sha256": digest(HERE / "parity.c"),
        "budget_sha256": digest(BUDGET),
        "harness_sha256": {
            p.name: digest(p)
            for p in sorted(HERE.iterdir())
            if p.suffix in {".c", ".cc", ".h", ".ld", ".py", ".txt"}
        },
        "sx_symforce_scaled_error_limit": SCALED_ERROR_LIMIT,
        "cases": CASES,
        "repeats": REPEATS,
        "arithmetic": "binary32 kernels, contraction and fast math disabled. Linked Arm libgcc float-to-integer conversion may use binary64 internally.",
    }


def validate(results, row):
    expected = row["parity"]["output_sha256"]
    for generator, result in results.items():
        host = result["host"]
        if result["arm"]["linked_allocation_symbols"]:
            raise ValueError(f"{generator} has linked allocator symbols")
        if generator in ("casadi-sx", "symforce"):
            error = host["vs_rumoca"]["max_case_scaled_error"]
            if not 0 <= error <= SCALED_ERROR_LIMIT:
                raise ValueError(
                    f"{generator} scaled error {error} exceeds {SCALED_ERROR_LIMIT}"
                )
        if (
            generator in ("rumoca", "loop", "casadi-mx")
            and host["outputs_sha256"] != expected
        ):
            raise ValueError(f"{generator} failed the pinned bitwise comparison")
    arm = results["rumoca"]["arm"]
    flash = arm["object_bytes"]["flash"]
    state = arm["caller_storage"]["instance_including_scratch_bytes"]
    failures = []
    for name, actual, limit in (
        ("object flash", flash, row["budget"]["text_bytes"]),
        ("state RAM", state, row["budget"]["state_bytes"]),
    ):
        if actual > limit:
            failures.append(f"{name} {actual} B exceeds {limit} B")
    if failures:
        raise ValueError("Rumoca exceeded its budget: " + ", ".join(failures))


def benchmark(args, row, report):
    kernel = row.get("battery")
    for generator in report["requested"]:
        directory = args.output / generator
        directory.mkdir()
        os.chdir(directory)
        result = measure(generator, args, row)
        result["host"]["vs_rumoca"] = compare(
            Path("outputs.bin").read_bytes(),
            (args.output / "rumoca/outputs.bin").read_bytes(),
            1 if kernel else 225,
        )
        if kernel:
            result["host"]["vs_binary64_oracle"] = battery.check(
                kernel, Path("outputs.bin").read_bytes()
            )
        report["results"][generator] = result
        (directory / "result.json").write_text(json.dumps(result, indent=2) + "\n")
    table = metrics.summary(report["results"])
    if kernel:
        table = (
            f"Battery {kernel}. Host timings are means of {battery.BATCH} calls per sample.\n"
            + table.replace("at A[0][0]", "at x[0]")
        )
    print(table, flush=True)
    (args.output / "summary.txt").write_text(table)
    if kernel:
        battery.validate(report["results"], kernel)
    else:
        validate(report["results"], row)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--limits", type=lambda p: budgets.parse(Path(p).read_text()))
    parser.add_argument("--battery", choices=list(battery.WIDTH))
    parser.add_argument("--smoke", action="store_true")
    parser.add_argument("--output", type=Path)
    for name in ("rumoca", "arm-toolchain"):
        parser.add_argument(
            "--" + name, type=lambda p: Path(p).resolve(), required=True
        )
    args = parser.parse_args()
    row = pins()
    os.environ.pop("MODELICAPATH", None)
    if args.output:
        args.output = args.output.resolve()
        args.output.mkdir(parents=True)
    else:
        root = Path("target/verification/generator-comparison").resolve()
        root.mkdir(parents=True, exist_ok=True)
        args.output = Path(tempfile.mkdtemp(dir=root))
    os.chdir(args.output)
    path = args.output / "report.json"
    print("Comparison report", path, flush=True)
    third_party = ["casadi-mx", "casadi-sx", "symforce"]
    report = {
        "repository_commit": subprocess.check_output(
            ["git", "-C", HERE, "rev-parse", "HEAD"], text=True
        ).strip(),
        "repository_dirty": bool(
            subprocess.check_output(
                ["git", "-C", HERE, "status", "--porcelain", "--untracked-files=normal"]
            )
        ),
        "rumoca_limits": {
            "object_flash_bytes": row["budget"]["text_bytes"],
            "state_including_scratch_bytes": row["budget"]["state_bytes"],
            "outputs_sha256": row["parity"]["output_sha256"],
        },
        "requested": ["rumoca", "loop"] + ([] if args.smoke else third_party),
        "excluded_by_smoke": third_party if args.smoke else [],
        "results": {},
    }
    try:
        report.update(setup(args))
        if args.battery:
            row = battery.configure(args.battery, report, digest)
        benchmark(args, row, report)
        if args.limits:
            budgets.sweep(args, row, report, measure, compare)
        report["passed"] = True
    except Exception as error:
        report["passed"] = False
        report["error"] = str(error)
        raise
    finally:
        report["unmeasured"] = [
            g for g in report["requested"] if g not in report["results"]
        ]
        path.write_text(json.dumps(report, indent=2) + "\n")


if __name__ == "__main__":
    main()
