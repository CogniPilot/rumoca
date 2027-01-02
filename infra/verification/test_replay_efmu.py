"""Negative controls on a copy of a freshly issued Production Code package."""

import copy
import shutil
import tempfile
from pathlib import Path

import replay_efmu as verify


def refused(action, reason):
    try:
        action()
    except ValueError as error:
        verify.require(reason in str(error), f"wrong rejection: {error}")
        return
    raise AssertionError(f"accepted invalid evidence: {reason}")


def terminal_controls(original, key):
    record, files = original
    changed = copy.deepcopy(record)
    schedule = changed["schedule"]
    plan = schedule.get(key)
    if plan is None:
        # The portable CI fixture has no placement. Inject an unissued one.
        plan = schedule[key] = {
            "operations": [None, "skip", {"cell": {"slot": 1, "indices": [0]}}],
            "direct": [1],
            "normal_status": 0,
            "elided": [],
        }
        if "terminal_initialization_plan" in schedule:
            plan["scratch_free"] = True
    elif "scratch_free" in plan:
        plan["scratch_free"] = not plan["scratch_free"]
    else:
        plan["normal_status"] ^= 1
    refused(lambda: verify.check_schema(changed), "schedule hash")
    changed["schedule_sha256"] = verify.digest(verify.canonical(schedule))
    if record["schedule"].get(key) is not None:
        verify.check_schema(changed)
    refused(lambda: verify.compare((changed, files), original), "replayed evidence")
    if "scratch_free" in plan:
        plan["scratch_free"] = 1
        refused(lambda: verify.check_schema(changed), "invalid terminal plan")
        plan["scratch_free"] = True
    plan["operations"] = ["unknown"]
    refused(lambda: verify.check_schema(changed), "unknown action")


def resource_controls(record):
    # Exercise both method-local coordinate systems even on the portable CI model.
    header = f"rumoca.deployed-resources.v1 {record['logical_solve_blake3']} {record['solve_blake3']}\n"
    rows = "".join(f"method {name} 1 4 2 6\n" for name in verify.METHODS[:4])
    rows += (
        "method InitializeStatesAndOutputs 3 4 4 8\naxis 1 0 1 1 2\naxis 2 0 2 2 2\n"
    )
    rows += "method DoStep 2 4 4 8\naxis 0 0 1 1 2\naxis 1 0 2 2 2\n"
    plan = {
        "direct": [1],
        "operations": [{"cell": {"slot": 1, "indices": [i]}} for i in (0, 1)],
        "normal_status": 0,
        "elided": [],
        "scratch_free": True,
    }
    schedule = dict(
        record["schedule"],
        terminal_plan=plan,
        terminal_initialization_plan=dict(plan, operations=[None, *plan["operations"]]),
    )
    example = dict(
        record,
        deployed_resource_certificate=header + rows,
        schedule=schedule,
        schedule_sha256=verify.digest(verify.canonical(schedule)),
    )
    verify.check_schema(example)
    for key in verify.PLACEMENTS:
        terminal_controls((example, {}), key)
    for before, after, reason in (
        ("v1 ", "v2 ", "identity"),
        ("DoStep 2", "Other 2", "lifecycle"),
        ("4 4 8", "4 4 7", "totals"),
        ("axis 2 0", "axis 3 0", "instruction ordinal"),
        ("axis 0 0", "axis 0 1", "axis ordinal"),
        ("axis 0 0 1 1", "axis 0 0 0 1", "axis bounds"),
        ("axis 0 0 1 1", "axis 0 0 1 2", "coordinate mismatch"),
        ("1 1 2\n", "1 1 3\n", "shape changed"),
        ("axis 2 0 2 2 2\n", "", "axis count"),
    ):
        changed = dict(
            example,
            deployed_resource_certificate=(header + rows).replace(before, after, 1),
        )
        refused(lambda changed=changed: verify.check_schema(changed), reason)
    # Consistent forged points and intervals can still duplicate one cell.
    changed = copy.deepcopy(example)
    changed["deployed_resource_certificate"] = (header + rows).replace(
        "axis 2 0 2 2", "axis 2 0 1 1"
    )
    init = changed["schedule"]["terminal_initialization_plan"]
    init["operations"][2] = init["operations"][1]
    changed["schedule_sha256"] = verify.digest(verify.canonical(changed["schedule"]))
    refused(lambda: verify.check_schema(changed), "cell order")


def negative_controls(args):
    verify.require(
        verify.archive_name("GalecCliPkg.Inner") == "GalecCliPkg_Inner.efmu",
        "qualified model name",
    )
    for name in ("A..B", ".A", "A.", "A.B/../C"):
        refused(lambda name=name: verify.archive_name(name), "unsafe model name")
    original = verify.package(args.package, args.receipt_sha256)
    record, files = original
    for key in verify.PLACEMENTS:
        if key in record["schedule"] or key == "terminal_plan":
            terminal_controls(original, key)
    resource_controls(record)
    refused(
        lambda: verify.check_schema(dict(record, input_bound_k=0)), "input assumption"
    )
    refused(
        lambda: verify.check_schema(dict(record, finite_step_certificate="")),
        "finite proof",
    )
    changed = copy.deepcopy(record)
    changed["schedule"]["compact_workspace"] = not changed["schedule"][
        "compact_workspace"
    ]
    refused(lambda: verify.check_schema(changed), "schedule hash")
    changed["schedule_sha256"] = verify.digest(verify.canonical(changed["schedule"]))
    refused(lambda: verify.compare((changed, files), original), "replayed evidence")

    with tempfile.TemporaryDirectory(prefix="receipt-control-") as tmp:
        root = Path(tmp)
        archive = root / args.package.name
        receipt = archive.with_suffix(".efmu.evidence.json")
        receipt.write_bytes(verify.canonical(changed))
        check = lambda: verify.package(archive, args.receipt_sha256)
        refused(check, "receipt SHA-256 mismatch")
        shutil.copyfile(args.package.with_suffix(".efmu.evidence.json"), receipt)
        archive.write_bytes(b"changed archive")
        refused(check, "SHA-256 mismatch")
        shutil.copyfile(args.package, archive)
        directory = archive.with_suffix("")
        shutil.copytree(args.package.with_suffix(""), directory)
        (directory / verify.AC).write_bytes(b"changed artifact")
        refused(check, "directory inventory or hash mismatch")
        bad = root / "modified"
        bad.write_bytes(b"changed input")
        for pin in (args.compiler_sha256, args.entry_sha256):
            refused(lambda pin=pin: verify.check_pin(bad, pin), "SHA-256 mismatch")


if __name__ == "__main__":
    negative_controls(verify.parser().parse_args())
