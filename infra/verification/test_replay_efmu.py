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


def negative_controls(args):
    verify.require(
        verify.archive_name("GalecCliPkg.Inner") == "GalecCliPkg_Inner.efmu",
        "qualified model name",
    )
    for name in ("A..B", ".A", "A.", "A.B/../C"):
        refused(lambda name=name: verify.archive_name(name), "unsafe model name")
    original = verify.package(args.package, args.receipt_sha256)
    record, files = original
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
