"""Replay two trusted MatchedAD benchmark directories with the same host driver.

python3 ad_special.py BEFORE AFTER --output NEW_DIR [--extended]
Any changed bit fails, including a quiet NaN sign or payload. The separate
classification diagnostic grants no arithmetic waiver. This differential
does not establish which build is correct or prove fault rollback.
"""

import argparse
import itertools
import json
import struct
import subprocess
import sys
import tempfile
from collections import Counter
from pathlib import Path

from ad import oracle
from compare import COMMON, HERE, digest

DRIVER = Path(__file__).resolve().with_suffix(".c")
PC = "product/MatchedAD/ProductionCode"
EXPANDED = "expanded/MatchedAD.mo"
ALGORITHM = "product/MatchedAD/AlgorithmCode/MatchedAD.alg"
OBJECTS = ("host0.o", "host1.o")
WORDS = (
    0,
    0x80000000,
    1,
    0x80000001,
    0x00800000,
    0x3F800000,
    0xBF800000,
    0x7F7FFFFF,
    0xFF7FFFFF,
    0x7F800000,
    0xFF800000,
    0x7FC00000,
)
EXTRA = (0xFFC12345, 0x7FC23456)
INPUT = struct.Struct("<8I")
OUTPUT = struct.Struct("<14I")
RECOVERY = (0, 0, 0, 0, 0x3F800000, 0xBF800000, 0, 0, 0, 0, 0, 0, 0, 0)
FIELDS = [
    f"{field}[{i - start}]"
    for field, (start, stop) in oracle.FIELDS.items()
    for i in range(start, stop)
] + ["status"]


def corpus(words):
    """Alternate each adversarial pair with a +0 recovery on the same state."""
    stream = bytearray()
    for i, j in itertools.combinations(range(8), 2):
        for x, y in itertools.product(words, repeat=2):
            row = [0x3F800000, 0xBF800000] * 4
            row[i], row[j] = x, y
            stream.extend(INPUT.pack(*row))
            stream.extend(bytes(INPUT.size))
    return bytes(stream)


def artifact(root, compiler, target):
    path = root / "report.json"
    report = json.loads(path.read_text())
    data = report["results"]["rumoca"]
    if (
        report["passed"] is not True
        or report["compilers"][0] != compiler
        or report["host_target"] != target
        or report["common_options"] != COMMON
        or report["sha256"]["MatchedAD.mo"] != digest(HERE / "ad/MatchedAD.mo")
    ):
        raise ValueError(f"unmatched or failed host benchmark: {path}")
    sources = data["sources"]
    objects = data["host"]["object_sha256"]
    if set(objects) != set(OBJECTS):
        raise ValueError(f"unexpected host objects: {path}")
    required = [
        EXPANDED,
        ALGORITHM,
        *(
            f"{PC}/{stem}.{ext}"
            for stem in ("MatchedAD", "rumoca_galec_kernels")
            for ext in ("h", "c")
        ),
    ]
    recorded = {k: sources[k] for k in required}
    recorded.update(objects)
    recorded["source/MatchedAD.mo"] = report["sha256"]["MatchedAD.mo"]
    for name, expected in recorded.items():
        if digest(root / "rumoca" / name) != expected:
            raise ValueError(f"artifact digest mismatch: {root}/rumoca/{name}")
    return {
        "report_sha256": digest(path),
        "inline_policy": report.get("inline_policy"),
        "representatives": report.get("representatives"),
        "benchmark_dirty": report["repository_dirty"],
        "benchmark_commit": report["repository_commit"],
        "benchmark_inputs_sha256": report["sha256"],
        "solve_blake3": data["solve_blake3"],
        "sources_sha256": sources,
        "host_objects_sha256": objects,
    }


def run(root, inputs):
    # Struct layout may change, so compile identical source with each matched header.
    path = root.resolve() / "rumoca"
    with tempfile.TemporaryDirectory() as work:
        exe = Path(work) / "replay"
        subprocess.run(
            [
                "gcc",
                *COMMON,
                "-std=c99",
                "-I",
                path / PC,
                DRIVER,
                *(path / name for name in OBJECTS),
                "-lm",
                "-o",
                exe,
            ],
            cwd=work,
            check=True,
        )
        return subprocess.run(
            [exe], input=inputs, cwd=work, stdout=subprocess.PIPE, check=True
        ).stdout


def issue(index, x, y, recovery):
    if index == 13:
        return "unexpected_status" if x or y else None
    if recovery and (x != RECOVERY[index] or y != RECOVERY[index]):
        return "incorrect_recovery"
    # Inspect raw binary32 words. A host float conversion may quiet a signaling NaN.
    if any(0x7F800000 < (word & 0x7FFFFFFF) < 0x7FC00000 for word in (x, y)):
        return "nonquiet_nan"
    if x == y:
        return None
    if all((word & 0x7FFFFFFF) >= 0x7FC00000 for word in (x, y)):
        if (x ^ y) == 0x80000000:
            return "qnan_sign"
        return "qnan_sign_payload" if (x ^ y) & 0x80000000 else "qnan_payload"
    return "value_bits"


def compare(inputs, before, after):
    steps, tail = divmod(len(inputs), INPUT.size)
    if (
        not steps
        or steps % 2
        or tail
        or len(before) != steps * OUTPUT.size
        or len(before) != len(after)
    ):
        raise ValueError("incomplete input or output streams")
    counts = Counter()
    details = []
    for step, (row, a, b) in enumerate(
        zip(
            INPUT.iter_unpack(inputs),
            OUTPUT.iter_unpack(before),
            OUTPUT.iter_unpack(after),
            strict=True,
        )
    ):
        recovery = bool(step % 2)
        if recovery and any(row):
            raise ValueError("expected +0 recovery input")
        for i, (x, y) in enumerate(zip(a, b, strict=True)):
            kind = issue(i, x, y, recovery)
            if kind:
                counts[kind] += 1
                details.append(
                    {
                        "step": step,
                        "recovery": recovery,
                        "input": [f"{word:08x}" for word in row],
                        "field": FIELDS[i],
                        "before": f"{x:08x}",
                        "after": f"{y:08x}",
                        "kind": kind,
                    }
                )
    return {
        "passed": not details,
        "bit_exact": before == after,
        "exact_except_quiet_nan_representation": all(
            k.startswith("qnan_") for k in counts
        ),
        "all_status_zero": not counts["unexpected_status"],
        "all_recoveries_exact": not any(d["recovery"] for d in details),
        "affected_steps": len({d["step"] for d in details}),
        "steps": steps,
        "paired_inputs": steps // 2,
        "issue_counts": dict(counts),
        "issues": details,
    }


def require_schedules(before, after):
    if (
        before["inline_policy"] != "none"
        or before["representatives"] != []
        or after["inline_policy"] != "all"
        or after["representatives"] != [0, 1, 2, 3, 4, 5, 6, 7, 2, 3, 4]
        or before["solve_blake3"] == after["solve_blake3"]
        or before["benchmark_inputs_sha256"] != after["benchmark_inputs_sha256"]
    ):
        raise ValueError(
            "expected separate and shared schedules from one matched build"
        )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("before", type=Path)
    parser.add_argument("after", type=Path)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument(
        "--extended",
        action="store_true",
        help="also pair two distinct signed quiet NaN payloads",
    )
    parser.add_argument(
        "--class-only",
        action="store_true",
        help="Gate exact finite/infinity/status/recovery and quiet-NaN positions. Still report all unequal bits.",
    )
    args = parser.parse_args()
    if sys.byteorder != "little":
        raise ValueError("little-endian host required")
    compiler = subprocess.check_output(["gcc", "--version"], text=True).splitlines()[0]
    target = subprocess.check_output(["gcc", "-dumpmachine"], text=True).strip()
    a, b = (artifact(root, compiler, target) for root in (args.before, args.after))
    if args.class_only:
        require_schedules(a, b)
    for key in (EXPANDED, ALGORITHM):
        if a["sources_sha256"][key] != b["sources_sha256"][key]:
            raise ValueError(f"unmatched input: {key}")
    words = WORDS + (EXTRA if args.extended else ())
    inputs = corpus(words)
    args.output.mkdir(parents=True, exist_ok=False)
    before, after = (run(root, inputs) for root in (args.before, args.after))
    report = compare(inputs, before, after)
    hashes = {}
    for name, data in (
        ("inputs.bin", inputs),
        ("before.bin", before),
        ("after.bin", after),
    ):
        path = args.output / name
        path.write_bytes(data)
        hashes[name] = digest(path)
    report.update(
        scope="Host MatchedAD differential only. Strict verdict counts every changed bit. Quiet-class gate permits only quiet NaN sign and payload changes. Zero status and exact recovery required. No fault rollback or full arithmetic proof.",
        host_target=target,
        compiler=compiler,
        options=COMMON + ["-std=c99"],
        before=a,
        after=b,
        driver_sha256=digest(DRIVER),
        replay_sha256=digest(__file__),
        streams_sha256=hashes,
        word_values=[f"{v:08x}" for v in words],
        record="little-endian binary32 words x[3],direction[3],seed[2] -> y[2],J[6],tangent[2],pullback[3],uint32 status. Zero-based indices.",
    )
    report["gate"] = "quiet-class" if args.class_only else "strict-bits"
    report["gate_passed"] = (
        report["exact_except_quiet_nan_representation"]
        if args.class_only
        else report["passed"]
    )
    (args.output / "report.json").write_text(json.dumps(report, indent=2) + "\n")
    print(args.output / "report.json", report["issue_counts"])
    return 0 if report["gate_passed"] else 1


if __name__ == "__main__":
    sys.exit(main())
