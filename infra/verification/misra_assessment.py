# SPDX-License-Identifier: Apache-2.0
"""Build or replay a private MISRA C:2025 generator assessment.

Inventory is a flat JSON mapping from "Rule n.m" or "Dir n.m" to class.
Hash compact UTF-8 JSON with sorted keys. Build creates a new private ledger.
Check reconstructs the ledger and returns 1 while any current row remains
open, 2 on input or replay errors. A zero status never authorizes release.

Optional records are {"scope_sha256": ..., "rows": {id: review}}. Use the
scope digest from the first build. Review fields are listed in REVIEW_KEYS.
Evidence links are {kind,path,sha256,locator,result}. Use a relative path
within the records directory and a unique UTF-8 anchor in an original
assessment note. Each locator starts with [id|kind|result], for example
[Rule 9.1|static|supporting]. Results are supporting, adverse or unknown.
Reviewers independently establish the meaning, sufficiency and authenticity
of the referenced records.
"""

import argparse
import hashlib
import json
import os
import re
import sys
from collections import Counter
from pathlib import Path

import misra_allocation
from misra_generator import DOMAIN, PARTIAL

ROOT = Path(__file__).resolve().parents[2]
EDITION = "MISRA C:2025"
INVENTORY_SHA256 = "3e939910fb0a69c8fa6840771682b92bdd3a1b0022b2765824847c183594fa68"
COUNTS = {
    ("Dir", "required"): 14,
    ("Dir", "advisory"): 8,
    ("Rule", "mandatory"): 22,
    ("Rule", "required"): 140,
    ("Rule", "advisory"): 38,
    ("Rule", "disapplied"): 1,
    ("Rule", "withdrawn"): 5,
}
INACTIVE = {"withdrawn", "disapplied"}
OBLIGATIONS = {
    "template-local",
    "typed-substitution",
    "whole-program",
    "runtime/standard-library",
    "target",
    "manual/process",
    "deviation",
}
REVIEW_KEYS = {
    "applicability",
    "rationale",
    "obligations",
    "constructs",
    "domain",
    "argument",
    "guard",
    "negative_test",
    "basis_dispositions",
    "reviewer_id",
    "evidence",
    "deviations",
    "gaps",
}
CRATES = (
    "rumoca",
    "rumoca-core",
    "rumoca-ir-galec",
    "rumoca-phase-galec",
    "rumoca-ir-solve",
    "rumoca-phase-solve",
    "rumoca-phase-schedule",
    "rumoca-phase-codegen",
    "rumoca-compile",
)
TESTS = (
    "crates/rumoca-ir-galec/tests/integration",
    "crates/rumoca/tests/suite_galec_fmu",
)


def require(condition, reason):
    if not condition:
        raise ValueError(reason)


def canonical(data):
    return json.dumps(
        data, allow_nan=False, sort_keys=True, separators=(",", ":")
    ).encode()


def digest(data):
    return hashlib.sha256(data).hexdigest()


def unique(pairs):
    obj = dict(pairs)
    require(len(obj) == len(pairs), "duplicate JSON key")
    return obj


def read_object(path):
    data = json.loads(path.read_text(encoding="utf-8"), object_pairs_hook=unique)
    require(isinstance(data, dict), "expected JSON object")
    return data


def inventory(path, expected, edition):
    require(edition == EDITION, "wrong edition")
    ids = read_object(path)
    require(
        expected == INVENTORY_SHA256 == digest(canonical(ids)),
        "inventory digest mismatch",
    )
    counts = Counter()
    for name, category in ids.items():
        match = re.fullmatch(r"(Rule|Dir) [1-9][0-9]*\.[1-9][0-9]*", name)
        require(match and isinstance(category, str), "invalid guideline entry")
        counts[match[1], category] += 1
    require(counts == COUNTS, "wrong classification counts")
    require(PARTIAL.keys() <= ids.keys(), "unknown source argument ID")
    return ids


def local_bytes(root, name):
    rel = Path(name)
    require(not rel.is_absolute() and ".." not in rel.parts, "unsafe reference")
    path = root.resolve() / rel
    require(path.resolve() == path and path.is_file(), "missing or indirect reference")
    return path.read_bytes()


def source_scope(root):
    """Hash the generator slice, its configuration, source tests and this assessment."""
    paths = {
        "Cargo.toml",
        "Cargo.lock",
        "rust-toolchain.toml",
        "infra/verification/misra_generator.py",
        "infra/verification/misra_allocation.py",
        "infra/verification/misra_assessment.py",
        "infra/verification/test_misra_assessment.py",
        "crates/rumoca-phase-codegen/src/templates/embedded-c-galec/symbols.jinja",
        "crates/rumoca-phase-codegen/src/codegen/solve_block_renderer.rs",
    }
    for crate in CRATES:
        paths.add(f"crates/{crate}/Cargo.toml")
        build = f"crates/{crate}/build.rs"
        if (root / build).is_file():
            paths.add(build)
    for folder in [f"crates/{name}/src" for name in CRATES] + list(TESTS):
        files = sorted((root / folder).rglob("*.rs"))
        require(files, f"missing sources in {folder}")
        paths.update(path.relative_to(root).as_posix() for path in files)
    for target in DOMAIN["targets"]:
        folder = root / "crates/rumoca-phase-codegen/src/templates" / target
        for name in (
            "target.toml",
            "model.c.jinja",
            "model.h.jinja",
            "kernels.c.jinja",
            "kernels.h.jinja",
        ):
            paths.add((folder / name).relative_to(root).as_posix())
        paths.update(p.relative_to(root).as_posix() for p in folder.rglob("*.jinja"))
    anchors = {}
    for row in PARTIAL.values():
        for name, needle in row["source_refs"]:
            anchors.setdefault(name, set()).add(needle.encode())
    require(anchors.keys() <= paths, "unbound source reference")
    hashes, templates = {}, {}
    for name in sorted(paths):
        data = local_bytes(root, name)
        require(
            data and all(a in data for a in anchors.get(name, ())),
            f"missing content or source anchor in {name}",
        )
        hashes[name] = digest(data)
        if name in misra_allocation.INPUTS:
            templates[name] = data.decode("utf-8")
    return {
        "edition": EDITION,
        "inventory_sha256": INVENTORY_SHA256,
        "domain": DOMAIN,
        "source_sha256": hashes,
        "allocation_obligation": misra_allocation.allocation_obligation(templates),
    }


def text(value):
    return isinstance(value, str) and bool(value.strip())


def check_links(folder, links, name):
    require(isinstance(links, list), "expected evidence list")
    kinds, seen, gaps = set(), set(), []
    for link in links:
        require(
            isinstance(link, dict)
            and link.keys() == {"kind", "path", "sha256", "locator", "result"}
            and all(map(text, link.values())),
            "incomplete evidence reference",
        )
        kind = link["kind"]
        require(
            kind
            in {
                "invariant",
                "static",
                "negative-test",
                "manual",
                "process",
                "deviation",
            },
            "unknown evidence kind",
        )
        data = local_bytes(folder, link["path"])
        require(
            data.strip() and digest(data) == link["sha256"], "empty or stale evidence"
        )
        locator = link["locator"]
        result = link["result"]
        key = (link["sha256"], locator)
        require(
            key not in seen
            and locator.startswith(f"[{name}|{kind}|{result}]")
            and data.count(locator.encode()) == 1
            and data.strip() != locator.strip().encode(),
            "foreign, ambiguous or missing evidence locator",
        )
        seen.add(key)
        require(
            result in {"supporting", "adverse", "unknown"}, "unexpected evidence result"
        )
        if result == "supporting":
            kinds.add(kind)
        else:
            gaps.append(f"{kind} evidence is {result}.")
    return kinds, gaps


def review_gaps(review, folder, name):
    basis = PARTIAL.get(name)
    require(
        isinstance(review, dict) and review.keys() == REVIEW_KEYS,
        "invalid review fields",
    )
    for field in ("rationale", "domain", "reviewer_id"):
        require(text(review[field]), "missing review context")
    for field in ("argument", "guard", "negative_test"):
        require(
            review[field] is None or text(review[field]), "invalid argument or control"
        )
    for field in ("obligations", "constructs", "gaps", "deviations"):
        require(
            isinstance(review[field], list) and all(map(text, review[field])),
            "invalid list",
        )
    obligations = set(review["obligations"])
    require(
        obligations and obligations <= OBLIGATIONS and review["constructs"],
        "missing constructs or invalid obligation",
    )
    applies = review["applicability"]
    require(
        applies in ("applicable", "not-applicable", "unknown"), "invalid applicability"
    )
    kinds, gaps = check_links(folder, review["evidence"], name)
    gaps.extend(review["gaps"])
    if "manual" not in kinds:
        gaps.append("Missing review evidence.")
    if "manual/process" in obligations and "process" not in kinds:
        gaps.append("Missing process evidence.")
    if review["deviations"] or "deviation" in obligations or "deviation" in kinds:
        gaps.append("Project deviation requires separate disposition.")
    if applies == "unknown":
        gaps.append("Applicability unresolved.")
    dispositions = review["basis_dispositions"]
    required = set(basis["gaps"]) if basis else set()
    require(
        isinstance(dispositions, dict)
        and dispositions.keys() <= required
        and all(map(text, dispositions.values())),
        "unknown or malformed generator gap disposition",
    )
    if basis:
        if applies != "applicable" or not set(basis["obligations"]) <= obligations:
            gaps.append("Existing generator obligations not addressed.")
        if not set(basis["constructs"]) <= set(review["constructs"]):
            gaps.append("Existing generator constructs not covered.")
        # Every listed gap must point to a unique supporting review note.
        manual = Counter(
            link["locator"]
            for link in review["evidence"]
            if link["kind"] == "manual" and link["result"] == "supporting"
        )
        used = Counter(dispositions.values())
        for item in basis["gaps"]:
            locator = dispositions.get(item)
            if manual[locator] != 1 or used[locator] != 1:
                gaps.append(item)
    if applies == "applicable":
        if not review["argument"]:
            gaps.append("Missing preservation or process argument.")
        if name.startswith("Rule ") or obligations - {"manual/process", "deviation"}:
            if not review["guard"] or not kinds.intersection({"invariant", "static"}):
                gaps.append("Missing generator guard or static justification.")
            if not review["negative_test"] or "negative-test" not in kinds:
                gaps.append("Missing negative control evidence.")
    return gaps


def make_row(name, category, review, folder):
    inactive = category in INACTIVE
    basis = PARTIAL.get(name)
    if inactive:
        require(review is None and not basis, "non-current entry cannot carry a review")
    if review is not None:
        gaps = review_gaps(review, folder, name)
        status = "open" if gaps else "review-recorded"
    elif inactive:
        status, gaps = "non-current", []
    else:
        status = "open"
        gaps = (
            list(basis["gaps"])
            if basis
            else ["Applicability and enforcement not assessed."]
        )
        gaps.append("No independent review recorded.")
    initial = basis or {
        "obligations": [] if inactive else ["manual/process"],
        "constructs": [],
        "domain": "Outside current edition" if inactive else "Unassessed",
        "applicability": "not-current" if inactive else "unknown",
        "rationale": category if inactive else "Awaiting scope and construct review.",
        "argument": None,
        "guard": None,
        "negative_test": None,
        "source_refs": [],
    }
    return {
        "classification": category,
        "status": status,
        "generator_basis": initial,
        "review": review,
        "remaining_gaps": gaps,
        "deviations": review["deviations"] if review else None,
    }


def assess(args):
    ids = inventory(args.inventory, args.inventory_sha256, args.edition)
    scope = source_scope(ROOT)
    identity = digest(canonical(scope))
    reviews = {}
    folder = None
    if args.records:
        records = read_object(args.records)
        require(
            records.keys() == {"scope_sha256", "rows"}
            and records["scope_sha256"] == identity,
            "foreign or stale records",
        )
        reviews, folder = records["rows"], args.records.parent
        require(
            isinstance(reviews, dict)
            and reviews.keys() <= ids.keys()
            and all(isinstance(r, dict) for r in reviews.values()),
            "invalid review set",
        )
    rows = {
        name: make_row(name, category, reviews.get(name), folder)
        for name, category in sorted(ids.items())
    }
    return {
        "format": 1,
        "scope_sha256": identity,
        "scope": scope,
        "rows": rows,
        "status_counts": dict(Counter(row["status"] for row in rows.values())),
        "assessment": "documentary only",
        "release_authorized": False,
        "machine_proof_established": False,
        "compliance_established": False,
        "limitations": [
            "Source references are not executions or universal proof.",
            "Record hashes establish identity only. Review arguments and integration independently.",
        ],
    }


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=["build", "check"])
    parser.add_argument("--inventory", type=Path, required=True)
    parser.add_argument("--inventory-sha256", required=True)
    parser.add_argument("--edition", required=True)
    parser.add_argument("--ledger", type=Path, required=True)
    parser.add_argument("--records", type=Path)
    args = parser.parse_args(argv)
    try:
        ledger = assess(args)
        if args.action == "build":
            with open(
                args.ledger,
                "x",
                encoding="utf-8",
                opener=lambda name, flags: os.open(name, flags, 0o600),
            ) as output:
                json.dump(ledger, output, sort_keys=True, indent=2)
                output.write("\n")
        else:
            require(
                canonical(read_object(args.ledger)) == canonical(ledger),
                "ledger replay differs from sources, records or inventory",
            )
        print(
            "Documentary assessment only. No release authorization.",
            ledger["status_counts"],
            "scope_sha256",
            ledger["scope_sha256"],
        )
        return int(args.action == "check" and "open" in ledger["status_counts"])
    except (OSError, ValueError, RecursionError) as error:
        print("Assessment blocked:", error, file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main())
