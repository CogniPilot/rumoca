"""Replay vetted local cross-builds in QEMU. No board I/O or timing."""

import argparse
import json
import subprocess
from pathlib import Path

import compare
import m7_events


def replay(directory, compiler, qemu, result):
    if compare.digest(directory / "step.elf") != result["arm"]["step_sha256"]:
        raise ValueError(f"step ELF differs from the measured build for {directory}")
    outputs = directory / "outputs.bin"
    if (
        outputs.stat().st_size != 57600
        or compare.digest(outputs) != result["host"]["outputs_sha256"]
    ):
        raise ValueError(f"invalid host outputs for {directory}")
    if (
        directory.name in ("rumoca", "tiled", "scheduled", "loop", "casadi-mx")
        and compare.digest(outputs) != compare.pins()["parity"]["output_sha256"]
    ):
        raise ValueError("host output differs from the pinned stream")
    include = directory
    if directory.name in ("rumoca", "tiled", "scheduled"):
        include = (
            directory
            / "product/GeneratorComparison_DiscreteProcessCovariance/ProductionCode"
        )
    objects = sorted(directory.glob("arm[0-9]*.o"))
    if {p.name: compare.digest(p) for p in objects} != result["arm"]["object_sha256"]:
        raise ValueError(f"Arm objects differ from the measured build for {directory}")
    if not objects:
        raise ValueError(f"missing Arm objects in {directory}")
    link = [
        str(compiler),
        *compare.COMMON,
        *compare.ARM,
        "-std=c99",
        "-I",
        str(include),
        "-I",
        str(compare.HERE),
        "-nostartfiles",
        "-Wl,--gc-sections",
        "-T",
        str(compare.HERE / "m7_smoke.ld"),
        str(compare.HERE / "m7_smoke.c"),
        *map(str, objects),
        "-lm",
        "-lc",
        "-lgcc",
        "-o",
        "emulation.elf",
    ]
    emulate = [
        qemu,
        "-M",
        "mps2-an500",
        "-cpu",
        "cortex-m7",
        "-nographic",
        "-semihosting-config",
        "enable=on,target=native",
        "-kernel",
        "emulation.elf",
    ]
    subprocess.run(link, cwd=directory, check=True)
    subprocess.run(emulate, cwd=directory, check=True, timeout=90)
    return {
        "cases": 64,
        "host_output_sha256": compare.digest(outputs),
        "step_sha256": result["arm"]["step_sha256"],
        "object_sha256": {p.name: compare.digest(p) for p in objects},
        "elf_sha256": compare.digest(directory / "emulation.elf"),
        "link": link,
        "emulate": emulate,
    }


def variants_for(report, compiler):
    variants = dict(report["results"])
    expected = {"rumoca", "loop"}
    if not report["excluded_by_smoke"]:
        expected.update(("casadi-mx", "casadi-sx", "symforce"))
    version = subprocess.check_output([compiler, "--version"], text=True).splitlines()[
        0
    ]
    if (
        report.get("passed") is not True
        or set(variants) != expected
        or set(report["requested"]) != expected
        or report["unmeasured"]
        or report["cases"] != compare.CASES
        or report["fixture_sha256"] != compare.digest(compare.FIXTURE)
        or report["parity_sha256"] != compare.digest(compare.HERE / "parity.c")
        or report["arm_target"] != "arm-none-eabi"
        or report["arm_options"] != compare.ARM
        or report["common_options"] != compare.COMMON
        or report["c_options"] != ["-std=c99"]
        or report["cxx_options"] != compare.CXX
        or version != report["compilers"][2]
        or "15.2.rel1" not in version.lower()
    ):
        raise ValueError("a successful matched covariance comparison is required")
    if "resource_check" in report:
        checks = report["resource_check"]
        variants.update(tiled=checks["tiled"], scheduled=checks["verified"])
    return variants


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--arm-toolchain", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--qemu", default="qemu-system-arm")
    parser.add_argument(
        "--tcg-header",
        type=Path,
        help="Also count guest events with QEMU plugins and the v10.0.0 qemu-plugin.h",
    )
    args = parser.parse_args()
    out = args.output.resolve()
    (out / "emulation.json").unlink(missing_ok=True)
    report = json.loads((out / "report.json").read_text())
    compiler = args.arm_toolchain.resolve() / "bin/arm-none-eabi-gcc"
    variants = variants_for(report, compiler)
    evidence = {
        "report_sha256": compare.digest(out / "report.json"),
        "qemu": subprocess.check_output(
            [args.qemu, "--version"], text=True
        ).splitlines()[0],
        "machine": "mps2-an500",
        "silicon_timing": None,
        "functional": {},
    }
    plugin = out / "m7_events.so"
    ceilings = None
    if args.tcg_header:
        evidence["tcg"] = m7_events.build(args.tcg_header, plugin, evidence["qemu"])
        ceilings = evidence["tcg"]["dispatch_ceilings"]
    for name, variant in variants.items():
        item = replay(out / name, compiler, args.qemu, variant)
        evidence["functional"][name] = item
        print(f"{name}: emulated Cortex-M7 matched 64 host outputs (14,400 scalars)")
        if args.tcg_header:
            policy = name
            if name == "scheduled":
                selected = report["resource_check"]["selected"]
                policy = {"tiled": "tiled", "none": "rumoca", "all": "rumoca"}[selected]
            limit = ceilings[policy] if ceilings else None
            item["events"] = m7_events.count(out / name, compiler, plugin, item, limit)
            peak = item["events"]["summary"]["dispatches"]["max"]
            print(f"{name}: max TCG dispatches {peak}, ceiling {limit}")
    (out / "emulation.json").write_text(json.dumps(evidence, indent=2) + "\n")


if __name__ == "__main__":
    main()
