"""Calibrate two linked product regions and replay public compiler decisions on Linux."""

import argparse
import itertools
import json
import os
import platform
import shutil
import statistics
import subprocess
import tomllib
from pathlib import Path

import metrics
import product_trials
import workspace_evidence
from budgets import TARGET
from compare import COMMON, digest, run, solve_digest

FIXTURE = Path(__file__).resolve().parent / "product_graph"
OPTIONS = ("portable", "scalar", "tiled")
PAIRS = list(itertools.product(OPTIONS, repeat=2))
SAMPLES, TRAIN, BATCH = 31, 16, 4096
CC = ["gcc", "-std=c99", *COMMON, "-fno-pie", "-fno-asynchronous-unwind-tables"]
if platform.machine() == "x86_64":
    CC.append("-mno-red-zone")
LINK = [
    "-no-pie",
    "-nostdlib",
    "-Wl,--gc-sections,-e,ProductGraph_dostep,-Map=step.map",
]


def compile_graph(args, name, config, rejection=None):
    directory = args.output / name
    directory.mkdir()
    os.chdir(directory)
    shutil.copytree(TARGET, "target")
    with Path("target/target.toml").open("a") as file:
        file.write("\n[product_graph]\n" + config + "\n")
    command = [
        str(args.rumoca_binary),
        "compile",
        str(FIXTURE / "ProductGraph.mo"),
        "--model",
        "ProductGraph",
        "--target",
        str(directory / "target"),
        "--source-root",
        str(FIXTURE),
        "--cache-dir",
        "cache",
        "-o",
        "product",
    ]
    Path("commands.jsonl").write_text(json.dumps(command) + "\n")
    process = subprocess.run(command, check=False, stderr=subprocess.PIPE, text=True)
    Path("compiler.log").write_text(process.stderr)
    if rejection:
        if (
            process.returncode <= 0
            or rejection not in process.stderr
            or "RUMOCA_GRAPH " in process.stderr
            or any(p.is_file() for p in Path("product").rglob("*"))
        ):
            raise ValueError(
                f"{name}: expected rejection before rendering: {process.stderr}"
            )
        return {
            "diagnostic": rejection,
            "status": process.returncode,
            "log_sha256": digest("compiler.log"),
        }
    if process.returncode:
        raise ValueError(f"{name} compilation failed: {process.stderr}")
    (line,) = [s for s in process.stderr.splitlines() if s.startswith("RUMOCA_GRAPH ")]
    graph = json.loads(line.removeprefix("RUMOCA_GRAPH "))
    a, b = graph["sites"]
    if (
        graph["model"] != "ProductGraph"
        or a["id"] == b["id"]
        or a["inputs"] != [None, None]
        or b["inputs"] != [0, None]
        or any(
            site["shape"] != [3, 3, 3]
            or site["transpose_rhs"]
            or not (site["scalar"] and site["tiled"])
            for site in [a, b]
        )
    ):
        raise ValueError(f"wrong graph topology or variants: {graph}")
    return graph


def measure(graph):
    (model,) = Path("product").glob("*/ProductionCode/ProductGraph.c")
    (alg,) = Path("product").glob("*/AlgorithmCode/*.alg")
    header = model.with_suffix(".h")
    if solve_digest([model, header]) != graph["solve_blake3"]:
        raise ValueError("compiler decision differs from generated Solve identity")
    banner = model.read_text()
    selected = " / ".join(graph["choices"])
    if (
        f"compact workspace, ordered products: {selected}\n" not in banner
        or "RUMOCA_GRAPH trace" not in banner
        or "scalarize policy:" in banner
        or "contraction tiles enabled" in banner
    ):
        raise ValueError("generated product provenance differs from site choices")
    if graph["workspace"] != "compact" or graph["layout"] != "dense":
        raise ValueError("unexpected product workspace")
    workspace = workspace_evidence.replay(
        Path.cwd(),
        {
            "sources": {str(path): digest(path) for path in (model, header)},
            "solve_blake3": graph["solve_blake3"],
        },
    )
    run(*CC, "-c", model, "-o", "model.o")
    run(*CC, *LINK, "model.o", "-o", "step.elf")
    if run("nm", "-u", "step.elf").strip():
        raise ValueError("unpriced host helper")
    frames = metrics.frames([Path("model.o")])
    if any(frame["classification"] != "static" for frame in frames):
        raise ValueError("no static stack bound")
    text, data, bss = map(int, run("size", "step.elf").splitlines()[1].split()[:3])
    parts = metrics.sections(
        run("size", "-A", "step.elf"), {"text": text, "data": data}
    )
    metrics.check_link_map(Path("step.map").read_text(), "ProductGraph_dostep", parts)
    run(
        *CC,
        "-no-pie",
        "-I",
        model.parent,
        f"-DBATCH={BATCH}",
        f"-DSAMPLES={SAMPLES}",
        FIXTURE / "driver.c",
        "model.o",
        "-o",
        "test",
    )
    storage, *times = run("./test").splitlines()
    state, scratch = map(int, storage.split())
    if len(times) != SAMPLES or not 0 < scratch < state:
        raise ValueError("invalid step measurements")
    raw = list(map(int, times))
    return {
        "graph": graph,
        "workspace": workspace,
        "linked": {
            "choices": graph["choices"],
            "solve_blake3": graph["solve_blake3"],
            "step_sha256": digest("step.elf"),
            "flash_bytes": text + data,
            "scratch_bytes": scratch,
            "stack_bound_bytes": sum(f["bytes"] for f in frames),
            "nonstack_ram_bytes": state + data + bss,
        },
        "sections_bytes": parts | {"bss": bss},
        "frames": frames,
        "sha256": {
            p.name: digest(p)
            for p in (alg, model, header, Path("model.o"), Path("step.map"))
        },
        "executable_sha256": digest("test"),
        "batch_ns": raw,
        "wall_ns": metrics.distribution([t / BATCH for t in raw]),
        **split_timings(raw),
        "oracle_and_nonfinite_recovery_passed": True,
    }


def split_timings(raw):
    """Preserve batch order within a probe. Never sort before splitting."""
    if len(raw) != SAMPLES:
        raise ValueError("incomplete calibration batches")
    held_out = [t / BATCH for t in raw[TRAIN:]]
    validation = metrics.distribution(held_out)
    validation["mad"] = statistics.median(
        abs(t - validation["median"]) for t in held_out
    )
    return {
        "fit_ns": metrics.distribution([t / BATCH for t in raw[:TRAIN]]),
        "held_out_ns": validation,
    }


def fit(observed):
    # Balanced two-factor least squares. Split the common intercept equally.
    # Shift all charges together if interactions would make one nonpositive.
    values = [o["fit_ns"]["median"] for o in observed]
    half = statistics.mean(values) / 2
    prices = [
        {
            v: round(
                statistics.mean(
                    t for pair, t in zip(PAIRS, values, strict=True) if pair[i] == v
                )
                - half
            )
            for v in OPTIONS
        }
        for i in range(2)
    ]
    shift = max(0, 1 - min(min(row.values()) for row in prices))
    return [{v: cost + shift for v, cost in row.items()} for row in prices], shift


def footprint(entry):
    row = entry["linked"]
    return {
        "flash": row["flash_bytes"],
        "scratch": row["scratch_bytes"],
        "stack": row["stack_bound_bytes"],
        "ram": row["nonstack_ram_bytes"] + row["stack_bound_bytes"],
    }


def target(report, profile, prices, limits):
    lines = [
        'mode="optimize"',
        "budget=4096",
        f"profile={json.dumps(profile)}",
        f'reference_solve_blake3="{report["reference_solve_blake3"]}"',
    ]
    lines.extend(f"max_{key}_bytes={value}" for key, value in limits.items())
    for site, row in zip(report["sites"], prices, strict=True):
        for variant, ns in row.items():
            lines.extend(
                [
                    "[[product_graph.measurements]]",
                    f"site={json.dumps(site['id'])}",
                    f'implementation="{variant}"',
                    f"samples_ns=[{ns}]",
                ]
            )
    for item in report["observed"]:
        lines.append("[[product_graph.linked]]")
        samples = [round(t / BATCH) for t in item["batch_ns"][TRAIN:]]
        lines.append(f"observed_step_ns={json.dumps(samples)}")
        lines.extend(f"{k}={json.dumps(v)}" for k, v in item["linked"].items())
    return "\n".join(lines)


def ranking(rows, feasible, costs, chosen):
    """Compare all feasible pairs, separating ties from strict orderings."""
    medians = {p: rows[p]["held_out_ns"]["median"] for p in feasible}
    fastest = min(medians, key=medians.get)
    pairs = {"concordant": 0, "discordant": 0, "tied_in_either": 0}
    for a, b in itertools.combinations(feasible, 2):
        sign = (costs[a] - costs[b]) * (medians[a] - medians[b])
        if sign == 0:
            pairs["tied_in_either"] += 1
        else:
            pairs["concordant" if sign > 0 else "discordant"] += 1
    return {
        "observed_regret_ns": medians[chosen] - medians[fastest],
        "fastest_observed_feasible": fastest,
        "selected_rank": 1 + sum(t < medians[chosen] for t in medians.values()),
        "pair_counts": pairs,
        "ranking": [
            {
                "choices": p,
                "predicted_ns": costs[p],
                "held_out_median_ns": medians[p],
                "held_out_mad_ns": rows[p]["held_out_ns"]["mad"],
            }
            for p in sorted(feasible, key=medians.get)
        ],
    }


def replay(args, report, name, prices, limits, synthetic=None):
    profile = report["profile"] + (" synthetic ns" if synthetic else " factorial fit")
    if name == "host-balanced":
        profile += " balanced blocks"
    config = target(report, profile, prices, limits)
    graph = compile_graph(args, name, config)
    evidence = tomllib.loads("[product_graph]\n" + config)["product_graph"]
    del evidence["mode"]
    chosen = tuple(graph["choices"])
    costs = {(a, b): prices[0][a] + prices[1][b] for a, b in PAIRS}
    rows = dict(zip(PAIRS, report["observed"], strict=True))
    feasible = [
        pair
        for pair, row in rows.items()
        if all(footprint(row)[key] <= value for key, value in limits.items())
    ]
    if (
        chosen not in feasible
        or (synthetic and chosen != synthetic)
        or min(feasible, key=costs.get) != chosen
        or graph["duration_ns"] != costs[chosen]
        or graph["unconstrained_ns"] != min(costs.values())
        or not graph["complete"]
        or not 0 < graph["evaluations"] <= 4096
        or graph["profile"] != profile
        or graph["evidence"] != evidence
        or graph["sites"] != report["sites"]
        or graph["reference_solve_blake3"] != report["reference_solve_blake3"]
    ):
        raise ValueError(f"{name}: graph selection disagrees with exhaustive oracle")
    samples = [round(t / BATCH) for t in rows[chosen]["batch_ns"][TRAIN:]]
    predicted = costs[chosen]
    slower = sum(4 * t > 5 * predicted for t in samples)
    faster = sum(4 * t < 3 * predicted for t in samples)
    if graph["observed_ns"] != statistics.median(samples) or graph[
        "prediction_warning"
    ] != (max(slower, faster) >= len(samples) - len(samples) // 5):
        raise ValueError(f"{name}: hardware prediction check disagrees with samples")
    actual = measure(graph)
    if (
        actual["linked"] != rows[chosen]["linked"]
        or graph["step_sha256"] != actual["linked"]["step_sha256"]
        or actual["sha256"] != rows[chosen]["sha256"]
    ):
        raise ValueError(f"{name}: failed to reproduce linked selection")
    report["replays"][name] = {
        "limits_bytes": limits,
        "synthetic_prices": bool(synthetic),
        "site_ns": prices,
        "feasible_count": len(feasible),
        "rebuild": actual,
        **ranking(rows, feasible, costs, chosen),
    }


def negative_controls(args, report, prices, limits):
    config = target(
        report, report["replays"]["host"]["rebuild"]["graph"]["profile"], prices, limits
    )
    # Reject stale evidence even in an unselected row.
    selected = report["replays"]["host"]["rebuild"]["linked"]["solve_blake3"]
    unselected = next(
        row["linked"]["solve_blake3"]
        for row in report["observed"]
        if row["linked"]["solve_blake3"] != selected
    )
    stale = "0" * 64
    wrong = 'site="f4294967295.d4294967295"'
    invalid = "invalid product graph measurement"
    cases = {
        "no-feasible": (
            config.replace(f"max_flash_bytes={limits['flash']}", "max_flash_bytes=1"),
            "no feasible linked assignment",
        ),
        "budget": (
            config.replace("budget=4096", "budget=1"),
            "exhausted its transition budget",
        ),
        "stale-reference": (
            config.replace(report["reference_solve_blake3"], stale, 1),
            "stale reference Solve",
        ),
        "stale-linked": (
            config.replace(
                f'\nsolve_blake3="{unselected}"', f'\nsolve_blake3="{stale}"'
            ),
            "stale linked Solve",
        ),
        "wrong-site": (
            config.replace(f"site={json.dumps(report['sites'][0]['id'])}", wrong, 1),
            invalid,
        ),
        "extra-site": (
            config
            + "\n[[product_graph.measurements]]\n"
            + wrong
            + '\nimplementation="scalar"\nsamples_ns=[10]',
            invalid,
        ),
    }
    tests = report["negative_controls"] = {}
    for case, (bad, expected) in cases.items():
        if bad == config:
            raise ValueError(f"unchanged negative control: {case}")
        tests[case] = compile_graph(args, "reject-" + case, bad, expected)


def validate_inputs(args, report, limits):
    # Fit only on the original input. Freeze both public CLI replays before
    # any invocation with a new input, including the selection and all prices.
    os.chdir(args.output)
    training = product_trials.collect(
        args.output, PAIRS, report["observed"], BATCH, "training"
    )
    prices, shift = fit([{"fit_ns": row["ns_per_step"]} for row in training["rows"]])
    replay(args, report, "host-balanced", prices, limits)
    methods = {}
    for name in ("host", "host-balanced"):
        decision = report["replays"][name]
        left, right = decision["site_ns"]
        chosen = tuple(decision["rebuild"]["graph"]["choices"])
        costs = {(a, b): left[a] + right[b] for a, b in PAIRS}
        methods[name] = (chosen, costs)

    validation = report["input_validation"] = {
        "scope": (
            "The sequential and balanced fits use 16 and 18 training batches per "
            "schedule respectively. Both replay before either new input. Each new "
            "input has 18 position-balanced blocks in fresh processes. Gaps are "
            "relative to the fastest observed median on that input. Ties in either "
            "ranking count separately. Shared host, graph and build, without "
            "inference about other workloads or targets. No timing gate."
        ),
        "training": training,
        "common_shift_ns_per_site": shift,
        "held_out": [],
    }
    os.chdir(args.output)
    for name in ("fractional", "cancellation"):
        case = product_trials.collect(
            args.output, PAIRS, report["observed"], BATCH, name
        )
        rows = {
            row["choices"]: {"held_out_ns": row["ns_per_step"]} for row in case["rows"]
        }
        case["scores"] = {}
        for method, (chosen, costs) in methods.items():
            score = ranking(rows, PAIRS, costs, chosen)
            best = score["ranking"][0]["held_out_median_ns"]
            case["scores"][method] = {
                **score,
                "chosen": chosen,
                "regret_percent": 100 * score["observed_regret_ns"] / best,
            }
        validation["held_out"].append(case)


def exercise(args, report):
    rows = report["observed"]
    for pair in PAIRS:
        config = 'mode="probe"'
        if pair != ("portable", "portable"):
            config += f"\nchoices={json.dumps(pair)}"
        graph = compile_graph(args, "-".join(pair), config)
        if (
            tuple(graph["choices"]) != pair
            or graph["sites"] != report.setdefault("sites", graph["sites"])
            or graph["reference_solve_blake3"]
            != report.setdefault(
                "reference_solve_blake3", graph["reference_solve_blake3"]
            )
        ):
            raise ValueError("probe altered the graph or reference")
        item = measure(graph)
        if (
            rows
            and item["sha256"]["ProductGraph.alg"]
            != rows[0]["sha256"]["ProductGraph.alg"]
        ):
            raise ValueError("probe changed reference Algorithm Code")
        rows.append(item)
    if len({r["linked"]["solve_blake3"] for r in rows}) != len(PAIRS):
        raise ValueError("distinct product schedules did not reach Solve")
    prices, shift = fit(rows)
    report["common_shift_ns_per_site"] = shift
    for (a, b), row in zip(PAIRS, rows, strict=True):
        predicted = prices[0][a] + prices[1][b]
        row["fit_residual_ns"] = row["fit_ns"]["median"] - predicted
        row["held_out_residual_ns"] = row["held_out_ns"]["median"] - predicted
    limits = {key: max(footprint(r)[key] for r in rows) for key in footprint(rows[0])}
    replay(args, report, "host", prices, limits)
    validate_inputs(args, report, limits)
    negative_controls(args, report, prices, limits)
    tight = limits | {"flash": min(footprint(r)["flash"] for r in rows)}
    replay(args, report, "host-min-flash", prices, tight)
    # Illustrate real mixed selections with the same fit. Probe each measured
    # budget vector exactly once, in ascending linked-size order. Report up
    # to two distinct mixed winners if this machine admits them. These
    # retrospective thresholds are examples, never fixed CI tolerances.
    seen = set()
    for row in sorted(rows, key=lambda r: footprint(r)["flash"]):
        ceiling = footprint(row)
        feasible = [
            pair
            for pair, item in zip(PAIRS, rows, strict=True)
            if all(footprint(item)[k] <= value for k, value in ceiling.items())
        ]
        best = min(feasible, key=lambda p: prices[0][p[0]] + prices[1][p[1]])
        if best[0] != best[1] and best not in seen:
            replay(args, report, "host-mixed-" + "-".join(best), prices, ceiling)
            seen.add(best)
        if len(seen) == 2:
            break
    # Keep all nine measured resource rows. Each control has precisely
    # enough headroom for its intended mixed assignment.
    for expected in [("portable", "scalar"), ("scalar", "tiled")]:
        synthetic = [{v: 10 if v == best else 50 for v in OPTIONS} for best in expected]
        ceiling = footprint(rows[PAIRS.index(expected)])
        replay(
            args,
            report,
            "synthetic-" + "-".join(expected),
            synthetic,
            ceiling,
            expected,
        )


def summary(report):
    lines = [
        "### Two connected matrix products on the Linux host",
        "",
        (
            "Linked bytes include read-only sections and the data load image. "
            "Peak RAM includes caller scratch once and a conservative sum of static frames. "
            "These are host costs, without hardware interrupts or reentry."
        ),
        "",
        "| Budget | First / second | Linked B | Peak RAM B | Scratch B | Stack B | Fit ns | Rebuilt median / p95 ns | Held-out rank | Gap ns |",
        "|---|---|---:|---:|---:|---:|---:|---:|---:|---:|",
    ]
    for name, replayed in report["replays"].items():
        row = replayed["rebuild"]
        costs, run, graph = footprint(row), row["wall_ns"], row["graph"]
        warning = " ⚠" if graph["prediction_warning"] else ""
        lines.append(
            f"| {name} | {' / '.join(graph['choices'])} | {costs['flash']} | "
            f"{costs['ram']} | {costs['scratch']} | {costs['stack']} | "
            f"{graph['duration_ns']}{warning} | {run['median']:.1f} / {run['p95']:.1f} | "
            f"{replayed['selected_rank']} / {replayed['feasible_count']} | "
            f"{replayed['observed_regret_ns']:.1f} |"
        )
    pairs = report["replays"]["host"]["pair_counts"]
    lines.extend(
        [
            "",
            (
                f"Original host fit uses the first {TRAIN} batches per probe. The last {SAMPLES - TRAIN} "
                "give the rank and median gap to the fastest eligible probe. "
                f"Across all schedules {pairs['concordant']} pairs agree, "
                f"{pairs['discordant']} disagree and {pairs['tied_in_either']} tie in either ranking. "
                "See JSON for median absolute deviations. This checks later samples on the "
                "same host, inputs and shapes. ⚠ indicates persistent held-out prediction error. "
                "Synthetic prices "
                "exercise deterministic selections. Host budgets come from this run. "
                "All nine schedules passed the binary32 oracle and nonfinite recovery. "
                "No fault branch or board timing was tested here."
            ),
        ]
    )
    lines.extend(product_trials.summary(report["input_validation"]))
    return "\n".join(lines) + "\n"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--rumoca-binary", required=True, type=Path)
    parser.add_argument("--output", required=True, type=Path)
    args = parser.parse_args()
    args.rumoca_binary = args.rumoca_binary.resolve()
    args.output = args.output.resolve()
    args.output.mkdir(parents=True)
    os.chdir(args.output)
    report = {
        "passed": False,
        "observed": [],
        "replays": {},
        "clock": "CLOCK_MONOTONIC wall ns per call averaged over each batch",
        "warmup_steps": BATCH,
        "batch_steps": BATCH,
        "batches": SAMPLES,
        "fit_batches": TRAIN,
        "held_out_batches": SAMPLES - TRAIN,
        "validation": "Replay rankings use later batches within each sequential probe. Separate input_validation scores frozen fits on new inputs. Rank, pair counts, median absolute deviations and gaps are descriptive, without a timing gate or claim of independence. Rebuilds are separate runs.",
        "stack": "Sum of all model .su frames, including discarded functions. No recursion, interrupts or caller. Undefined helpers rejected.",
        "scope": "Host binary32 only. flash_bytes is linked step text + rodata + data load. No Arm size or timing claim.",
        "pricing": "Additive fit to 9 measured step medians. Site charge = nearest integer row or column mean minus half grand mean, shifted equally for positivity. No isolated region timings.",
        "oracle": "Ordered binary32, cancellation at each site, signed zero, normal extremes, infinities, NaN and valid recovery. Status zero. No fault or rollback branch exercised.",
        "expected_W": [[40, 9, 17], [-165, -5, 150], [129, 104, 201]],
    }
    path = args.output / "report.json"
    print("Product graph report", path, flush=True)
    try:
        report["repository_commit"] = run(
            "git", "-C", FIXTURE, "rev-parse", "HEAD"
        ).strip()
        report["repository_dirty"] = bool(
            run("git", "-C", FIXTURE, "status", "--porcelain")
        )
        report["cpu"] = next(
            (
                line.split(":", 1)[1].strip()
                for line in Path("/proc/cpuinfo").read_text().splitlines()
                if line.startswith("model name") and ":" in line
            ),
            platform.machine(),
        )
        report["profile"] = " ".join(
            [
                platform.platform(),
                report["cpu"],
                run("gcc", "-dumpmachine").strip(),
                run("gcc", "--version").splitlines()[0],
                *CC,
                *LINK,
            ]
        )
        report["sha256"] = {
            p.name: digest(p)
            for p in [
                args.rumoca_binary,
                Path(__file__),
                Path(product_trials.__file__),
                FIXTURE / "ProductGraph.mo",
                FIXTURE / "driver.c",
            ]
        }
        exercise(args, report)
        (args.output / "report.md").write_text(summary(report))
        report["passed"] = True
        for name, replayed in report["replays"].items():
            print(
                name,
                replayed["rebuild"]["linked"]["choices"],
                "observed host regret ns",
                replayed["observed_regret_ns"],
            )
    except Exception as error:
        report["error"] = str(error)
        raise
    finally:
        path.write_text(json.dumps(report, indent=2) + "\n")


if __name__ == "__main__":
    main()
