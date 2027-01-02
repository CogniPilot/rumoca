"""Optional QEMU TCG dispatch and memory callbacks for matched numerical calls."""

import os
import re
import shlex
import subprocess
from pathlib import Path

import compare
import metrics

# Public QEMU v10.0.0 include/qemu/qemu-plugin.h. Never download at runtime.
HEADER_SHA256 = "ceca12f3ba448340b38223617b1c66d7b92e0e0d78687d1e108c42287542836e"
# Per-call maxima on QEMU 10.0.13 with Arm GNU 15.2.Rel1 and the pinned flags.
# These are empirical regression ceilings for the fixed input set only.
CEILINGS = {
    "rumoca": 316999,
    "tiled": 184814,
    "loop": 544919,
    "casadi-mx": 353058,
    "casadi-sx": 149501,
    "symforce": 168715,
}
FIELDS = (
    "dispatches",
    "read_callbacks",
    "write_callbacks",
    "read_bytes",
    "write_bytes",
)


def build(header, destination, version, *, probe=False):
    header = header.resolve()
    if header.name != "qemu-plugin.h" or compare.digest(header) != HEADER_SHA256:
        raise ValueError("expected pinned QEMU v10.0.0 qemu-plugin.h")
    glib = os.environ.get("TCG_GLIB_CFLAGS") or subprocess.check_output(
        ["pkg-config", "--cflags", "glib-2.0"], text=True
    )
    source = Path(__file__).with_name("m7_events.c")
    command = [
        "gcc",
        f"-DCASES={compare.CASES + int(probe)}",
        "-Wall",
        "-Wextra",
        "-Werror",
        "-O2",
        "-fvisibility=hidden",
        "-fPIC",
        "-shared",
        "-I",
        str(header.parent),
        *shlex.split(glib),
        str(source),
        "-o",
        str(destination),
    ]
    subprocess.run(command, check=True)
    return {
        "build": command,
        "header_sha256": HEADER_SHA256,
        "source_sha256": compare.digest(source),
        "plugin_sha256": compare.digest(destination),
        "scope": "Single vCPU. Step entry through return including nested helpers. No calling BL, startup, I/O or validation. Dispatch and guest data callbacks only. No cycles, bus transactions or silicon timing.",
        "dispatch_ceilings": (
            CEILINGS
            if not probe
            and version.split()[:4] == ["QEMU", "emulator", "version", "10.0.13"]
            else None
        ),
    }


def bounds(assembly, entry):
    calls = re.findall(
        r"^\s*([0-9a-f]+):\s+[0-9a-f]{4} [0-9a-f]{4}\s+bl\s+([0-9a-f]+) <"
        + re.escape(entry)
        + r">\s*$",
        assembly,
        re.MULTILINE,
    )
    if len(calls) != 1:
        raise ValueError(f"expected one direct Thumb BL to {entry} in main")
    site, start = (int(pc, 16) for pc in calls[0])
    return site, start


def summarize(output, ceiling, *, probe=False):
    rows = [list(map(int, line.split(","))) for line in output.splitlines()]
    if len(rows) != compare.CASES + int(probe) or any(
        len(row) != 6 or row[0] != index or min(row[1:]) <= 0
        for index, row in enumerate(rows)
    ):
        raise ValueError("incomplete or invalid TCG records")
    extra = (
        {"nan_probe": dict(zip(FIELDS, rows.pop(0)[1:], strict=True))} if probe else {}
    )
    fields = dict(zip(FIELDS, list(zip(*rows, strict=True))[1:], strict=True))
    stats = {name: metrics.distribution(values) for name, values in fields.items()}
    peak = stats["dispatches"]["max"]
    if ceiling is not None and peak > ceiling:
        raise ValueError(f"TCG dispatch count {peak} exceeds ceiling {ceiling}")
    return {
        **extra,
        "per_case": fields,
        "summary": stats,
        "max_dispatches_allowed": ceiling,
    }


def count(directory, compiler, plugin, evidence, ceiling, *, entry=None, probe=False):
    name = directory.name
    entry = entry or (
        "DiscreteProcessCovariance_dostep"
        if name in ("rumoca", "tiled", "scheduled")
        else name.replace("-", "_") + "_dpc"
    )
    objdump = compiler.with_name("arm-none-eabi-objdump")
    assembly = subprocess.check_output(
        [objdump, "-d", "--disassemble=main", "emulation.elf"], cwd=directory, text=True
    )
    site, start = bounds(assembly, entry)
    qemu, *args = evidence["emulate"]
    path = str(plugin).replace(",", ",,")
    command = [qemu, "-plugin", f"file={path},site={site:x},entry={start:x}", *args]
    if (
        compare.digest(directory / "emulation.elf") != evidence["elf_sha256"]
        or compare.digest(directory / "outputs.bin") != evidence["host_output_sha256"]
    ):
        raise ValueError(f"changed smoke image or output for {name}")
    process = subprocess.run(
        command,
        cwd=directory,
        text=True,
        stdout=subprocess.PIPE,
        timeout=90,
        check=True,
    )
    return {
        "command": command,
        "target": entry,
        "entry_pc": hex(start),
        "return_pc": hex(site + 4),
        **summarize(process.stdout, ceiling, probe=probe),
    }
