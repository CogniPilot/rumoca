"""Replay a trusted local generator-comparison --ad result in Cortex-M7 QEMU."""

import argparse
import json
import subprocess
from pathlib import Path

import compare
import m7_events
from ad import compare_ad, oracle

DRIVER = Path(__file__).with_suffix(".c")
LINKER = compare.HERE / "m7_smoke.ld"


def validate(report, source, compiler):
    expected = ["rumoca", "analytic"]
    if not report["excluded_by_smoke"]:
        expected.extend(compare_ad.OPTIONAL)
    version = subprocess.check_output([compiler, "--version"], text=True).splitlines()[
        0
    ]
    inputs = source / "inputs.bin"
    if (
        report.get("passed") is not True
        or report["excluded_by_smoke"] not in ([], compare_ad.OPTIONAL)
        or report["requested"] != expected
        or sorted(report["results"]) != sorted(expected)
        or report["unmeasured"]
        or report["cases"] != oracle.CASES
        or oracle.CASES != compare.CASES
        or report["input_sha256"] != compare.digest(inputs)
        or inputs.read_bytes() != oracle.stream()
        or report["arm_target"] != "arm-none-eabi"
        or report["arm_options"] != compare.ARM
        or report["common_options"] != compare.COMMON
        or report["cxx_options"] != compare.CXX
        or report["compilers"][2] != version
        or "15.2.rel1" not in version.lower()
    ):
        raise ValueError("expected successful matched AD comparison and pinned inputs")
    for name in ("MatchedAD.mo", "oracle.py", "compare_ad.py", "driver.c"):
        if report["sha256"][name] != compare.digest(compare_ad.HERE / name):
            raise ValueError(f"changed AD fixture: {name}")
    return expected


def check_host(name, result, outputs, probe):
    errors = oracle.check(outputs)
    if errors != result["max_absolute_errors"]:
        raise ValueError(f"changed AD error report for {name}")
    stats = result["nan_probe"].copy()
    expected_status = None if name in ("analytic", "symforce") else 0
    if stats["status"] != expected_status:
        raise ValueError(f"invalid AD probe status for {name}")
    # Wrappers with no native status return zero on success.
    stats["status"] = 0
    compare_ad.check_probe(name, probe, outputs[:52], stats)
    stats["status"] = expected_status
    if stats != result["nan_probe"]:
        raise ValueError(f"changed AD probe report for {name}")
    return errors


def replay(source, directory, compiler, qemu, result):
    name = directory.name
    directory.mkdir()
    arm, host = result["arm"], result["host"]
    objects = sorted(source.glob("arm[0-9]*.o"))
    checks = {
        "step.elf": arm["step_sha256"],
        "outputs.bin": host["outputs_sha256"],
        "nan.bin": host["nan_probe"]["sha256"],
    }
    options = []
    if name == "rumoca":
        header = "product/MatchedAD/ProductionCode/MatchedAD.h"
        checks[header] = result["sources"][header]
        options = ["-DRUMOCA", "-I", str((source / header).parent)]
    if (
        not objects
        or {p.name: compare.digest(p) for p in objects} != arm["object_sha256"]
        or any(compare.digest(source / p) != digest for p, digest in checks.items())
    ):
        raise ValueError(f"changed measured AD artifacts for {name}")
    outputs, probe = (
        (source / "outputs.bin").read_bytes(),
        (source / "nan.bin").read_bytes(),
    )
    errors = check_host(name, host, outputs, probe)
    (directory / "inputs.bin").write_bytes(oracle.stream())
    (directory / "outputs.bin").write_bytes(outputs)
    (directory / "nan.bin").write_bytes(probe)
    link = [
        str(compiler),
        *compare.COMMON,
        *compare.ARM,
        "-std=c99",
        f"-DCASES={oracle.CASES}",
        *options,
        "-nostartfiles",
        "-Wl,--gc-sections",
        "-T",
        str(LINKER),
        str(DRIVER),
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
    subprocess.run(link, cwd=directory, timeout=60, check=True)
    subprocess.run(emulate, cwd=directory, timeout=90, check=True)
    return {
        "step_sha256": arm["step_sha256"],
        "object_sha256": arm["object_sha256"],
        "elf_sha256": compare.digest(directory / "emulation.elf"),
        "host_output_sha256": host["outputs_sha256"],
        "finite_bit_exact_cases": oracle.CASES,
        "max_absolute_errors": errors,
        "nan_probe": host["nan_probe"],
        "link": link,
        "emulate": emulate,
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for arg in ("arm-toolchain", "comparison", "output"):
        parser.add_argument("--" + arg, required=True, type=Path)
    parser.add_argument("--qemu", default="qemu-system-arm")
    parser.add_argument(
        "--tcg-header",
        type=Path,
        help="Also count guest dispatches using the pinned QEMU v10.0.0 plugin header",
    )
    args = parser.parse_args()
    source, out = args.comparison.resolve(), args.output.resolve()
    compiler = args.arm_toolchain.resolve() / "bin/arm-none-eabi-gcc"
    report = json.loads((source / "report.json").read_text())
    variants = validate(report, source, compiler)
    out.mkdir(parents=True)
    evidence = {
        "report_sha256": compare.digest(source / "report.json"),
        "repository_commit": report["repository_commit"],
        "repository_dirty": report["repository_dirty"],
        "input_sha256": report["input_sha256"],
        "driver_sha256": compare.digest(DRIVER),
        "arm_compiler": report["compilers"][2],
        "joint_output_ranges": oracle.FIELDS,
        "linker_sha256": compare.digest(LINKER),
        "qemu": subprocess.check_output(
            [args.qemu, "--version"], text=True
        ).splitlines()[0],
        "machine": "mps2-an500",
        "scope": "Re-linked measured Arm objects. All 13 binary32 outputs per call vs oracle-checked host bytes. NaN positions checked, payloads ignored. Status zero and immediate zero recovery. No rollback branch.",
        "silicon_timing": None,
        "functional": {},
    }
    plugin = out / "m7_events.so"
    if args.tcg_header:
        evidence["tcg"] = m7_events.build(
            args.tcg_header, plugin, evidence["qemu"], probe=True
        )
    for name in variants:
        item = replay(
            source / name, out / name, compiler, args.qemu, report["results"][name]
        )
        evidence["functional"][name] = item
        print(f"{name}: emulated NaN probe and {oracle.CASES} joint AD cases matched")
        if args.tcg_header:
            entry = "MatchedAD_dostep" if name == "rumoca" else "step"
            item["events"] = m7_events.count(
                out / name, compiler, plugin, item, None, entry=entry, probe=True
            )
            print("Finite call dispatches:", item["events"]["summary"]["dispatches"])
    evidence["passed"] = True
    (out / "emulation.json").write_text(json.dumps(evidence, indent=2) + "\n")


if __name__ == "__main__":
    main()
