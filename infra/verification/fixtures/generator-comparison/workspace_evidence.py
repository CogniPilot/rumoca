"""Replay the covariance header's declared placements, independently of Solve."""

import hashlib
import json
import re

METHODS = {
    "initialize_constants",
    "initialize_tunable_parameters",
    "initialize_dependent_parameters",
    "initialize_inputs",
    "initialize_states_and_outputs",
    "dostep",
}
REAL = {"kind": "real", "profile": {"format": "binary32"}}
FIELDS = {"program", "register", "first", "last", "pool", "elements"}
FRAME = re.compile(
    r"/\* Solve workspace (\w+) (\{[^*]*\}) \*/\s*"
    r"struct \w+RumocaGalec(\w+) \{([^}]*)\};"
)


def unique(pairs):
    if len(dict(pairs)) != len(pairs):
        raise ValueError("duplicate workspace key")
    return dict(pairs)


def index(value):
    return type(value) is int and 0 <= value < 2**32


def intervals(plan, body):
    # This binary32 benchmark has only real array pools. Reject other types.
    capacities = []
    for declaration in body.splitlines():
        if "rumoca_galec_p" in declaration:
            match = re.fullmatch(
                r"\s*float rumoca_galec_p(\d+)\[([1-9]\d*)\];", declaration
            )
            if not match or match[1] != str(len(capacities)):
                raise ValueError("invalid C pool type or index")
            capacities.append(int(match[2]))
    root = plan["root_program"]
    if not index(root):
        raise ValueError("invalid root program")
    ends, seen = {}, set()
    for row in plan["intervals"]:
        if set(row) != FIELDS | {"scalar"} or not all(index(row[k]) for k in FIELDS):
            raise ValueError("invalid interval fields")
        program, register = row["program"], row["register"]
        if (
            (program, register) in seen
            or program > root
            or (program == root and register >= len(plan["uniform"]))
        ):
            raise ValueError("invalid or duplicate register")
        seen.add((program, register))
        pool = row["pool"]
        if (
            row["scalar"] != REAL
            or pool >= len(capacities)
            or not 1 < row["elements"] <= capacities[pool]
        ):
            raise ValueError("wrong pool type or capacity")
        if pool not in ends and row["elements"] != capacities[pool]:
            raise ValueError("incorrect initial pool size")
        if not ends.get(pool, -1) < row["first"] <= row["last"]:
            raise ValueError("overlapping or reversed closed lifetimes")
        ends[pool] = row["last"]
    if len(ends) != len(capacities):
        raise ValueError("unwitnessed C pool")
    return capacities, {r for p, r in seen if p == root}


def frame(owner, plan, body):
    aliases = ("uniform", "handoff", "result")
    if set(plan) != {"discard", "intervals", "root_program", *aliases}:
        raise ValueError("unknown workspace schema")
    if any(type(v) is not list for k, v in plan.items() if k != "root_program"):
        raise ValueError("invalid workspace lists")
    discard = plan["discard"]
    if any(type(v) is not bool for v in discard):
        raise ValueError("invalid discarded slots")
    outputs = {slot for slot, dead in enumerate(discard) if not dead}
    pools, allocated = intervals(plan, body)
    assigned = set(allocated)
    for kind in aliases:
        if len(plan[kind]) != len(plan["uniform"]):
            raise ValueError("inconsistent workspace register counts")
        used = set()
        for dest, src in enumerate(plan[kind]):
            if src is None:
                continue
            if dest in assigned or not index(src):
                raise ValueError("invalid or conflicting register placement")
            assigned.add(dest)
            if kind == "result":
                if owner in METHODS or src in used or src not in outputs:
                    raise ValueError("invalid private output")
            elif src >= dest:
                raise ValueError("invalid prior register")
            elif kind == "handoff" and (src not in allocated or src in used):
                raise ValueError("invalid carry handoff")
            used.add(src)
    if assigned.intersection(plan["uniform"]):
        raise ValueError("array used as scalar literal")
    return {"float_pool_elements": pools, **plan}


def replay(directory, result):
    headers, names = [], []
    for name, expected in result["sources"].items():
        data = (directory / name).read_bytes()
        if hashlib.sha256(data).hexdigest() != expected:
            raise ValueError(f"stale workspace artifact {name}")
        if name.endswith(".h") and b"Solve workspace" in data:
            headers.append(data.decode())
        if name.endswith(".c"):
            names.extend(
                re.findall(r"scratch->(?:methods|level\d+)\.(\w+);", data.decode())
            )
    if len(headers) != 1:
        raise ValueError("expected exactly one workspace header")
    text = headers[0]
    if f"Solve program digest (BLAKE3): {result['solve_blake3']}\n" not in text:
        raise ValueError("stale workspace identity")
    owners = {}
    for owner, raw, suffix, body in FRAME.findall(text):
        if owner in owners or suffix != owner.capitalize():
            raise ValueError("workspace owner mismatch")
        owners[owner] = frame(owner, json.loads(raw, object_pairs_hook=unique), body)
    functions = {f"fn{i}" for i in range(len(owners) - len(METHODS))}
    if (
        not functions
        or set(owners) != METHODS | functions
        or sorted(names) != sorted(owners)
        or len(owners) != text.count("/* Solve workspace")
    ):
        raise ValueError("incomplete workspace owners")
    return {
        "version": 1,
        "scope": "Declared closed intervals, pool bounds/types and alias links only. Solve use sets and initialization are not reconstructed.",
        "owners": owners,
    }
