"""GAL-032 host fixture index. Reconstruct links without executing evidence."""

import argparse
import json
import re
import tomllib
from pathlib import Path

import metrics
import product_graph as bench
import product_trials
import workspace_evidence
from compare import digest, solve_digest

HERE = Path(__file__).resolve().parent
LOCK = HERE.parents[3] / "Cargo.lock"
PRODUCT = Path("product/ProductGraph")
CODE = PRODUCT / "ProductionCode"
MODEL = CODE / "ProductGraph.c"
HEADER = MODEL.with_suffix(".h")
NEGATIVES = {
    "no-feasible": "no feasible linked assignment",
    "budget": "exhausted its transition budget",
    "stale-reference": "stale reference Solve",
    "stale-linked": "stale linked Solve",
    "wrong-site": "invalid product graph measurement",
    "extra-site": "invalid product graph measurement",
}


def require(condition, what):
    if not condition:
        raise ValueError(f"missing or inconsistent evidence: {what}")


def unique(pairs):
    require(len(pairs) == len(dict(pairs)), "duplicate JSON field")
    return dict(pairs)


def anchors(source, generated, sites):
    """Fixture mapping for review. A lowering may retain only the LHS anchor."""
    first, second = sites
    require(
        first["id"] != second["id"]
        and first["inputs"] == [None, None]
        and second["inputs"] == [0, None],
        "product dependency",
    )
    result = []
    for requirement, line, col, statement, site in [
        ("PG-01", 10, 3, "P := U * V;", first["id"]),
        ("PG-02", 11, 3, "W := P * T;", second["id"]),
        ("PG-03", 23, 5, "W := orderedProducts(U,V,T);", None),
    ]:
        require(
            source.splitlines()[line - 1] == " " * (col - 1) + statement, requirement
        )
        span = f"ProductGraph.mo:{line}:{col}-{line}:{col}"
        locations = [
            i
            for i, text in enumerate(generated.splitlines(), 1)
            if text.strip() == f"/* Modelica trace: {span}. */"
        ]
        require(locations and (site is None or re.fullmatch(r"f\d+\.d\d+", site)), span)
        result.append(
            {
                "requirement": requirement,
                "model_anchor": span,
                "site": site,
                "c_lines": locations,
                "test": "driver.c:check",
                "result": "G1.step",
            }
        )
    return result


def negative_logs(directory, controls):
    require(controls.keys() == NEGATIVES.keys(), "negative controls")
    for case, diagnostic in NEGATIVES.items():
        row = controls[case]
        root = directory / ("reject-" + case)
        log = root / "compiler.log"
        text = log.read_text()
        require(
            type(row["status"]) is int
            and row["status"] > 0
            and diagnostic == row["diagnostic"]
            and diagnostic in text
            and row["log_sha256"] == digest(log)
            and "RUMOCA_GRAPH " not in text
            and not any(f.is_file() for f in (root / "product").rglob("*")),
            case,
        )


def host_selection(directory, report):
    """Re-enumerate the fixture's fixed search space, without calling the DP."""
    host = report["replays"]["host"]
    graph = host["rebuild"]["graph"]
    probes = dict(zip(bench.PAIRS, report["observed"], strict=True))
    for pair, row in probes.items():
        root = directory / "-".join(pair)
        require(
            list(pair) == row["linked"]["choices"]
            and digest(root / "test") == row["executable_sha256"]
            and digest(root / "step.elf") == row["linked"]["step_sha256"]
            and row["oracle_and_nonfinite_recovery_passed"] is True
            and row["fit_ns"] == bench.split_timings(row["batch_ns"])["fit_ns"],
            pair,
        )
    left, right = host["site_ns"]
    limits = {
        key: max(bench.footprint(r)[key] for r in probes.values())
        for key in ("flash", "ram", "stack", "scratch")
    }
    require(
        bench.fit(report["observed"])[0] == [left, right]
        and limits == host["limits_bytes"]
        and host["synthetic_prices"] is False,
        "host fit or limits",
    )
    # All probes fit these maxima. Preserve the declared ordering for ties.
    costs = {(a, b): left[a] + right[b] for a, b in probes}
    best = min(costs, key=costs.get)
    require(
        graph["complete"] is True
        and graph["choices"] == list(best)
        and graph["duration_ns"] == costs[best]
        and graph["sites"] == report["sites"]
        and graph["reference_solve_blake3"] == report["reference_solve_blake3"]
        and graph["profile"] == report["profile"] + " factorial fit"
        and host["rebuild"]["linked"] == probes[best]["linked"]
        and host["rebuild"]["sha256"] == probes[best]["sha256"],
        "host selection",
    )
    return host["rebuild"]


def host_files(root, report, row):
    graph = row["graph"]
    (logged,) = [
        json.loads(line.removeprefix("RUMOCA_GRAPH "), object_pairs_hook=unique)
        for line in (root / "compiler.log").read_text().splitlines()
        if line.startswith("RUMOCA_GRAPH ")
    ]
    host = report["replays"]["host"]
    config = bench.target(
        report, graph["profile"], host["site_ns"], host["limits_bytes"]
    )
    target = (
        (bench.TARGET / "target.toml").read_text()
        + "\n[product_graph]\n"
        + config
        + "\n"
    )
    require(
        logged == graph
        and target == (root / "target/target.toml").read_text()
        and tomllib.loads(target)["product_graph"]
        == {"mode": "optimize", **graph["evidence"]},
        "compiler trace or target",
    )
    files = [
        MODEL,
        HEADER,
        PRODUCT / "AlgorithmCode/ProductGraph.alg",
        Path("model.o"),
        Path("step.map"),
    ]
    require(
        row["sha256"] == {p.name: digest(root / p) for p in files}
        and digest(root / "test") == row["executable_sha256"]
        and digest(root / "step.elf")
        == graph["step_sha256"]
        == row["linked"]["step_sha256"],
        "host binaries or code",
    )
    code = (root / MODEL).read_text()
    selected = " / ".join(graph["choices"])
    require(
        f"compact workspace, ordered products: {selected}\n" in code
        and solve_digest([root / MODEL, root / HEADER])
        == graph["solve_blake3"]
        == row["linked"]["solve_blake3"],
        "generated plan or Solve",
    )
    actual = workspace_evidence.replay(
        root,
        {
            "sources": {str(p): row["sha256"][p.name] for p in (MODEL, HEADER)},
            "solve_blake3": graph["solve_blake3"],
        },
    )
    require(actual == row["workspace"], "workspace")
    frames = metrics.frames([root / "model.o"])
    require(
        [{**f, "object": "model.o"} for f in frames] == row["frames"]
        and all(f["classification"] == "static" for f in frames)
        and sum(f["bytes"] for f in frames) == row["linked"]["stack_bound_bytes"],
        "static frames",
    )
    return anchors(
        (bench.FIXTURE / "ProductGraph.mo").read_text(), code, graph["sites"]
    )


def index(directory, compiler):
    report = json.loads(
        (directory / "report.json").read_text(), object_pairs_hook=unique
    )
    require(
        report["passed"] is True
        and "error" not in report
        and re.fullmatch("[a-f0-9]{40}", report["repository_commit"])
        and type(report["repository_dirty"]) is bool,
        "run status or revision",
    )
    root = directory / "host"
    inputs = [
        compiler,
        HERE / "product_graph.py",
        HERE / "product_trials.py",
        bench.FIXTURE / "ProductGraph.mo",
        bench.FIXTURE / "driver.c",
    ]
    require(
        len(report["sha256"]) == len(inputs)
        and report["sha256"] == {p.name: digest(p) for p in inputs},
        "compiler or fixture",
    )
    row = host_selection(directory, report)
    require(
        row["oracle_and_nonfinite_recovery_passed"] is True
        and [v for r in report["expected_W"] for v in r]
        == product_trials.EXPECTED["training"],
        "host oracle",
    )
    negative_logs(directory, report["negative_controls"])
    trace = host_files(root, report, row)
    files = [
        root / name
        for name in (
            "test",
            "target/target.toml",
            "compiler.log",
            "commands.jsonl",
            "model.o",
            "model.su",
            "step.elf",
            "step.map",
            MODEL,
            HEADER,
            CODE / "rumoca_galec_kernels.c",
            CODE / "rumoca_galec_kernels.h",
            PRODUCT / "AlgorithmCode/ProductGraph.alg",
        )
    ]
    files += [directory / "report.json", directory / "commands.jsonl"]
    files += [directory / ("reject-" + name) / "compiler.log" for name in NEGATIVES]
    for template in bench.TARGET.glob("*.jinja"):
        copy = root / "target" / template.name
        require(digest(copy) == digest(template), template.name)
        files.append(copy)
    graph = row["graph"]
    schema = json.loads(
        (HERE / "assurance.schema.json").read_text(), object_pairs_hook=unique
    )
    return {
        "format": "rumoca.host-evidence.v1",
        "credit": "none",
        "reported_revision": report["repository_commit"],
        "dirty": report["repository_dirty"],
        "compiler_sha256": digest(compiler),
        "inputs_sha256": {
            p.name: digest(p)
            for p in inputs[1:]
            + [
                LOCK,
                HERE / "assurance.schema.json",
                HERE / "assurance_replay.py",
                HERE / "workspace_evidence.py",
                HERE / "compare.py",
                HERE / "metrics.py",
            ]
        },
        "artifacts_sha256": {str(p.relative_to(directory)): digest(p) for p in files},
        "solve_blake3": graph["solve_blake3"],
        "reference_solve_blake3": graph["reference_solve_blake3"],
        "profile": graph["profile"],
        "choices": graph["choices"],
        "trace": trace,
        "results": schema["properties"]["results"]["const"],
        "open": schema["properties"]["open"]["const"],
    }


def check_or_record(directory, record, expected):
    path = directory / "assurance.json"
    data = (
        json.dumps(expected, indent=2, sort_keys=True, allow_nan=False) + "\n"
    ).encode()
    if record:
        with path.open("xb") as stream:
            stream.write(data)
    require(path.read_bytes() == data, "assurance index differs from replay")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--record", action="store_true")
    mode.add_argument("--check", action="store_true")
    parser.add_argument("directory", type=Path)
    parser.add_argument("compiler", type=Path)
    args = parser.parse_args()
    check_or_record(
        args.directory, args.record, index(args.directory, args.compiler.resolve())
    )
    print("ProductGraph host evidence links checked. No qualification credit.")


if __name__ == "__main__":
    main()
