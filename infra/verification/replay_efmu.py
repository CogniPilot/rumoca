"""Replay a pinned Production Code receipt using an explicitly trusted local CLI.

Supply trusted build-time pins separately. Do not derive the trusted executable,
command, source, target or paths from the received evidence. Both package forms
are read in place. A second compilation writes only to a fresh temporary tree.
"""

import argparse
import datetime
import hashlib
import itertools
import json
import math
import re
import subprocess
import tempfile
import uuid
import zipfile
from pathlib import Path

AC = "AlgorithmCode/manifest.xml"
PC = "ProductionCode/manifest.xml"
ROOT = "__content.xml"
MANIFESTS = (AC, PC, ROOT)
METHODS = (
    "InitializeConstants",
    "InitializeTunableParameters",
    "InitializeDependentParameters",
    "InitializeInputs",
    "InitializeStatesAndOutputs",
    "DoStep",
)
PLACEMENTS = {
    "terminal_initialization_plan": "InitializeStatesAndOutputs",
    "terminal_plan": "DoStep",
}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def digest(data):
    return hashlib.sha256(data).hexdigest()


def check_pin(path, expected):
    with path.open("rb") as stream:
        actual = hashlib.file_digest(stream, "sha256").hexdigest()
    require(actual == expected, f"SHA-256 mismatch: {path}")


def unique(pairs):
    obj = dict(pairs)
    require(len(obj) == len(pairs), "duplicate evidence key")
    return obj


def canonical(data):
    return json.dumps(
        data, sort_keys=True, separators=(",", ":"), ensure_ascii=False, allow_nan=False
    ).encode()


def check_terminal_plan(plan, with_scratch):
    """Check the wire shape only. Reissue the checked placement during replay."""
    if plan is None:
        return

    def indices(values):
        return type(values) is list and all(type(i) is int and i >= 0 for i in values)

    keys = {"operations", "direct", "normal_status", "elided"}
    if with_scratch:
        keys.add("scratch_free")
    require(
        type(plan) is dict
        and plan.keys() == keys
        and (not with_scratch or type(plan["scratch_free"]) is bool)
        and type(plan["operations"]) is list
        and indices(plan["direct"])
        and indices(plan["elided"])
        and type(plan["normal_status"]) is int
        and 0 <= plan["normal_status"] < 2**32,
        "invalid terminal plan",
    )
    for action in plan["operations"]:
        if action is None or action == "skip":
            continue
        require(type(action) is dict and action.keys() == {"cell"}, "unknown action")
        cell = action["cell"]
        require(
            type(cell) is dict
            and cell.keys() == {"slot", "indices"}
            and type(cell["slot"]) is int
            and cell["slot"] >= 0
            and indices(cell["indices"]),
            "invalid terminal cell",
        )


def check_coverage(plan, count, axes):
    """Cross-check terminal coordinates against reported Solve axes by ordinal."""
    require(len(plan["operations"]) == count, "terminal instruction count")
    cells = {}
    for op, action in enumerate(plan["operations"]):
        if type(action) is not dict:
            continue
        cell = action["cell"]
        point = tuple(cell["indices"])
        rows = axes.get(op, [])
        require(1 <= len(point) == len(rows) <= 2, "terminal axis count")
        shape = tuple(size for _, _, size in rows)
        for index, (low, high, _) in zip(point, rows, strict=True):
            require(low == high == index + 1, "terminal coordinate mismatch")
        expected, points = cells.setdefault(cell["slot"], (shape, []))
        require(shape == expected, "terminal shape changed")
        points.append(point)
    require(cells and sorted(cells) == plan["direct"], "terminal slot coverage")
    for shape, points in cells.values():
        # Check cardinality before constructing Cartesian pools from untrusted sizes.
        require(math.prod(shape) == len(points), "terminal cell count")
        expected = itertools.product(*map(range, shape))
        require(
            all(a == b for a, b in zip(expected, points, strict=True)),
            "terminal cell order",
        )


def check_resources(record):
    """Check arithmetic of disclosed rows. Only reissuance checks IR completeness."""
    text = record["deployed_resource_certificate"]
    if text is None:
        return
    require(type(text) is str and text.endswith("\n"), "invalid resource certificate")
    header, *rows = text[:-1].split("\n")
    require(
        header
        == f"rumoca.deployed-resources.v1 {record['logical_solve_blake3']} {record['solve_blake3']}",
        "resource identity mismatch",
    )
    methods = {}
    for row in rows:
        fields = row.split(" ")
        method = fields[0] == "method"
        require(
            len(fields) == 6 and (method or fields[0] == "axis"), "invalid resource row"
        )
        values = fields[2:] if method else fields[1:]
        require(
            all(re.fullmatch(r"0|[1-9][0-9]{0,19}", v) for v in values),
            "invalid resource integer",
        )
        if method:
            count, slots, registers, total = map(int, values)
            require(
                count < 2**64 and slots + registers == total < 2**64, "resource totals"
            )
            require(fields[1] not in methods, "duplicate resource method")
            axes = {}
            methods[fields[1]] = count, axes
            previous = -1
        else:
            op, axis, low, high, size = map(int, values)
            require(methods and previous <= op < count, "resource instruction ordinal")
            dims = axes.setdefault(op, [])
            require(axis == len(dims), "resource axis ordinal")
            require(1 <= low <= high <= size < 2**32, "resource axis bounds")
            dims.append((low, high, size))
            previous = op
    require(tuple(methods) == METHODS, "resource lifecycle")
    for key, name in PLACEMENTS.items():
        plan = record["schedule"].get(key)
        if plan is not None:
            check_coverage(plan, *methods[name])


def check_schema(record):
    require(type(record) is dict, "expected an evidence object")
    require(record.get("format") == "rumoca.efmu-evidence.v1", "unknown format")
    require(record.get("credit") == "none", "unexpected verification credit")
    require(record["finite_step_certificate"] is None, "unexpected finite proof")
    require(record["input_bound_k"] is None, "unexpected input assumption")
    for key in ("artifacts_sha256", "inputs_sha256", "source_sha256"):
        table = record[key]
        require(
            type(table) is dict and (table or key == "source_sha256"), f"missing {key}"
        )
        for name, value in table.items():
            require(name and re.fullmatch("[0-9a-f]{64}", value), f"invalid {key}")
    require("target.toml" in record["inputs_sha256"], "missing target identity")
    for key in ("solve_blake3", "reference_solve_blake3", "logical_solve_blake3"):
        require(re.fullmatch("[0-9a-f]{64}", record[key]), f"invalid {key}")
    require(record["misra"]["assessment"] == "unverified", "unexpected MISRA claim")
    require(record["efmi"]["conformance"] == "unverified", "unexpected eFMI claim")
    require(type(record["schedule"]) is dict, "missing schedule")
    schedule = record["schedule"]
    require(
        type(schedule["policy"]) is dict
        and type(schedule["compact_workspace"]) is bool
        and type(schedule["choices"]) is list
        and type(schedule["shared_calls"]) is list
        and schedule["selection"] in ("policy", "product_graph", "embedded_schedule"),
        "invalid schedule",
    )
    # Earlier v1 issuers had no placement field. Replay requires the exact
    # field set (including explicit null) produced by the pinned compiler.
    with_scratch = "terminal_initialization_plan" in schedule
    require(not with_scratch or "terminal_plan" in schedule, "missing terminal plan")
    for key in PLACEMENTS:
        check_terminal_plan(schedule.get(key), with_scratch)
    require(
        digest(canonical(schedule)) == record["schedule_sha256"],
        "schedule hash mismatch",
    )
    check_resources(record)


def package(path, pin=None):
    receipt = path.with_suffix(".efmu.evidence.json")
    raw = receipt.read_bytes()
    if pin is not None:
        require(digest(raw) == pin, "receipt SHA-256 mismatch")
    record = json.loads(raw, object_pairs_hook=unique)
    check_schema(record)
    check_pin(path, record["archive_sha256"])
    root = path.with_suffix("")
    require(root.is_dir() and not root.is_symlink(), "missing package directory")
    files = {}
    for item in root.rglob("*"):
        require(not item.is_symlink(), "symlink in package")
        if item.is_dir():
            continue
        require(item.is_file(), "non-file in package")
        files[item.relative_to(root).as_posix()] = item.read_bytes()
    require(
        {name: digest(data) for name, data in files.items()}
        == record["artifacts_sha256"],
        "directory inventory or hash mismatch",
    )
    with zipfile.ZipFile(path) as archive:
        require(
            sorted(archive.namelist()) == sorted(files), "archive inventory mismatch"
        )
        for member in archive.infolist():
            expected = files[member.filename]
            require(
                member.file_size == len(expected) and archive.read(member) == expected,
                f"archive member mismatch: {member.filename}",
            )
    return record, files


def session(files):
    """Read only the three root attributes issued by ArtifactSession."""
    ids = {}
    stamps = set()
    for name in MANIFESTS:
        data = files[name]
        (identifier,) = re.findall(rb' id="(\{[0-9a-f-]{36}\})"', data)
        require(uuid.UUID(identifier.decode()).version == 4, "expected a UUIDv4")
        ids[name] = identifier
        (stamp,) = re.findall(rb' generationDateAndTime="([^"]+)"', data)
        datetime.datetime.strptime(stamp.decode(), "%Y-%m-%dT%H:%M:%SZ")
        stamps.add(stamp)
    require(len(set(ids.values())) == len(ids) and len(stamps) == 1, "mixed session")
    return ids, stamps.pop()


def compare(original, replayed):
    record, files = original
    fresh, rebuilt = replayed
    volatile = {"artifacts_sha256", "archive_sha256"}
    fixed = {k: v for k, v in record.items() if k not in volatile}
    actual = {k: v for k, v in fresh.items() if k not in volatile}
    require(canonical(fixed) == canonical(actual), "replayed evidence differs")
    require(files.keys() == rebuilt.keys(), "replayed inventory differs")
    for name in files.keys() - set(MANIFESTS):
        require(files[name] == rebuilt[name], f"replay differs: {name}")

    # Reconstruct original XML bytes from fresh output in dependency order.
    # Only session identifiers, UTC timestamp and their dependent links vary.
    old_ids, old_time = session(files)
    new_ids, new_time = session(rebuilt)
    for name, links in ((AC, ()), (PC, (AC,)), (ROOT, (AC, PC))):
        expected = rebuilt[name].replace(new_ids[name], old_ids[name], 1)
        expected = expected.replace(new_time, old_time, 1)
        for link in links:
            old = hashlib.sha1(files[link]).hexdigest().encode()
            new = hashlib.sha1(rebuilt[link]).hexdigest().encode()
            expected = expected.replace(new_ids[link], old_ids[link], 1)
            expected = expected.replace(new, old, 1)
        require(files[name] == expected, f"replay differs: {name}")


def archive_name(model):
    # Match target_manifest::TargetModelIdentity while retaining the qualified CLI name.
    require(
        all(re.fullmatch(r"[A-Za-z_][A-Za-z_0-9]*", part) for part in model.split(".")),
        "unsafe model name",
    )
    return model.replace(".", "_") + ".efmu"


def replay(args):
    require(args.package.name == archive_name(args.model), "package/model mismatch")
    compiler = args.compiler.resolve(strict=True)
    entry = Path(args.entry)
    check_pin(compiler, args.compiler_sha256)
    check_pin(entry, args.entry_sha256)
    original = package(args.package, args.receipt_sha256)
    sources = original[0]["source_sha256"]
    require(
        not sources or args.entry_sha256 in sources.values(), "entry not in sources"
    )
    with tempfile.TemporaryDirectory(prefix="rumoca-replay-") as tmp:
        output = Path(tmp) / "output"
        subprocess.run(
            [
                str(compiler),
                "compile",
                args.entry,
                "--model",
                args.model,
                "--target",
                args.target,
                "--cache-dir",
                str(Path(tmp) / "cache"),
                *(
                    ["--inline-policy", args.inline_policy]
                    if args.inline_policy
                    else []
                ),
                "-o",
                str(output),
            ],
            check=True,
            timeout=300,
            stdout=subprocess.DEVNULL,
        )
        compare(original, package(output / args.package.name))
    check_pin(compiler, args.compiler_sha256)
    check_pin(entry, args.entry_sha256)
    record = original[0]
    resources = record["deployed_resource_certificate"] is not None
    return {
        "replayed": True,
        "credit": "none",
        "compiler_sha256": args.compiler_sha256,
        "entry_sha256": args.entry_sha256,
        "receipt_sha256": args.receipt_sha256,
        "source_buffers": len(sources),
        "archive_sha256": original[0]["archive_sha256"],
        "reported_axis_bounds_and_cell_sums_checked": resources,
        "terminal_cover_checked_against_reported_axes": [
            name
            for key, name in PLACEMENTS.items()
            if resources and record["schedule"].get(key) is not None
        ],
        "session_fields_reconstructed": ["UUIDs", "UTC timestamp", "manifest links"],
        "unverified": [
            "finite input premise and arithmetic",
            "numeric semantics",
            "target resources and timing",
            "eFMI conformance",
            "MISRA compliance",
            "tool qualification",
        ],
    }


def parser():
    p = argparse.ArgumentParser(description=__doc__)
    for flag in ("compiler", "package"):
        p.add_argument("--" + flag, type=Path, required=True)
    for flag in (
        "compiler-sha256",
        "receipt-sha256",
        "entry",
        "entry-sha256",
        "model",
        "target",
    ):
        p.add_argument("--" + flag, required=True)
    p.add_argument(
        "--inline-policy", choices=("none", "annotated", "cost-model", "all")
    )
    return p


if __name__ == "__main__":
    args = parser().parse_args()
    try:
        print(json.dumps(replay(args), sort_keys=True))
    except (
        OSError,
        KeyError,
        ValueError,
        TypeError,
        zipfile.BadZipFile,
        subprocess.SubprocessError,
    ) as error:
        raise SystemExit(f"eFMU replay failed: {error}") from error
