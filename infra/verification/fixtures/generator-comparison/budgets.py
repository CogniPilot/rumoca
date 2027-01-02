"""Calibrate the compiler's checked policies, then verify its actual choice."""

import json
import os
import shutil
import tomllib
from pathlib import Path

import workspace_evidence

HERE = Path(__file__).resolve().parent
TARGET = HERE.parents[3] / "crates/rumoca-phase-codegen/src/templates/galec-production"
FIELDS = ("flash", "scratch", "stack", "ram")
# Labels identify observations. Each pair is an actual compiler policy.
POLICIES = {"none": ("none", False), "all": ("all", False), "tiled": ("none", True)}


def parse(text):
    data = tomllib.loads(text)
    if set(data) != {*FIELDS, "objective"} or data["objective"] not in (
        *FIELDS,
        "preference",
    ):
        raise ValueError(
            "require objective and flash, scratch, stack, ram limits in bytes"
        )
    if any(type(data[k]) is not int or not 0 <= data[k] < 2**63 for k in FIELDS):
        raise ValueError("invalid byte limit")
    if data["flash"] == 0:
        raise ValueError("zero flash budget")
    return data


def observed(result):
    arm = result["arm"]
    return {
        "flash": arm["linked_step_bytes"]["flash"],
        "scratch": arm["caller_storage"]["scratch_bytes"],
        "stack": arm["stack_bound_bytes"],
        "ram": arm["peak_ram_bound_bytes"],
    }


def assessment(result, limits):
    values = observed(result)
    margins = {k: limits[k] - v if v is not None else None for k, v in values.items()}
    return {
        "fits": all(v is not None and v >= 0 for v in margins.values()),
        "headroom": margins,
    }


def write_target(directory, declaration):
    shutil.copytree(TARGET, directory)
    manifest = directory / "target.toml"
    original = manifest.read_text()
    # Tables stay open to EOF. Keep the original manifest's root keys at
    # the root when adding an array of schedule candidates.
    if declaration.startswith("[embedded_schedule]"):
        manifest.write_text(original + "\n" + declaration + "\n")
    else:
        manifest.write_text(declaration + "\n" + original)


def schedule(limits, candidates):
    rows = [
        "[embedded_schedule]",
        'profile = "arm-none-eabi 15.2.Rel1 cortex-m7 fpv5-d16 hard -Os binary32"',
        f'objective = "{limits["objective"]}"',
        *(f"max_{k}_bytes = {limits[k]}" for k in FIELDS),
    ]
    for policy, result in candidates.items():
        inline, tiled = POLICIES[policy]
        arm = result["arm"]
        if arm["stack_bound_bytes"] is None:
            raise ValueError(f"no inclusive stack bound for {policy}")
        rows.extend(
            [
                "[[embedded_schedule.candidates]]",
                f'inline_policy = "{inline}"',
                f"tile_contractions = {str(tiled).lower()}",
                f'solve_blake3 = "{result["solve_blake3"]}"',
                f'step_sha256 = "{arm["step_sha256"]}"',
                f"flash_bytes = {arm['linked_step_bytes']['flash']}",
                f"scratch_bytes = {arm['caller_storage']['scratch_bytes']}",
                f"nonstack_ram_bytes = {arm['nonstack_ram_bytes']}",
                f"stack_bound_bytes = {arm['stack_bound_bytes']}",
            ]
        )
    return "\n".join(rows)


def validate_variant(directory, baseline, result):
    if result["arm"]["linked_allocation_symbols"]:
        raise ValueError("scheduled kernel links allocator symbols")
    if result["host"]["outputs_sha256"] != baseline["host"]["outputs_sha256"]:
        raise ValueError("scheduled kernel altered finite outputs")
    if result["host"]["nan_probe"] != baseline["host"]["nan_probe"]:
        raise ValueError("scheduled kernel altered fault behavior")
    (alg,) = directory.glob("product/*/AlgorithmCode/*.alg")
    (original,) = (directory.parent / "rumoca").glob("product/*/AlgorithmCode/*.alg")
    if alg.read_bytes() != original.read_bytes():
        raise ValueError("scheduling changed the reference Algorithm Code")


def print_tiled(output, result):
    import metrics

    text = metrics.summary({"tiled": result})
    print(text, flush=True)
    with (output / "summary.txt").open("a") as stream:
        stream.write(text)


def sweep(args, row, report, measure, compare):
    limits = args.limits
    results = report["results"]
    baseline = results["rumoca"]
    check = report["resource_check"] = {"limits_bytes": limits}

    def compile_target(name, declaration):
        directory = args.output / name
        directory.mkdir()
        os.chdir(directory)
        target = directory / "target"
        write_target(target, declaration)
        result = measure("rumoca", args, row | {"target": target})
        validate_variant(directory, baseline, result)
        if name == "tiled" or (
            name == "scheduled"
            and "tiled" in check
            and result["solve_blake3"] == check["tiled"]["solve_blake3"]
        ):
            result["workspace_replay"] = workspace_evidence.replay(directory, result)
        result["host"]["vs_rumoca"] = compare(
            (directory / "outputs.bin").read_bytes(),
            (args.output / "rumoca/outputs.bin").read_bytes(),
            1 if args.battery else 225,
        )
        (directory / "result.json").write_text(json.dumps(result, indent=2) + "\n")
        return result

    alternative = compile_target("inline-all", 'inline_policy = "all"')
    candidates = {"none": baseline, "all": alternative}
    check["identical_step_elf"] = (
        baseline["arm"]["step_sha256"] == alternative["arm"]["step_sha256"]
    )
    check["inline_all"] = alternative
    variants = {"inline-all": alternative}
    if not args.battery:
        tiled = compile_target("tiled", "tile_contractions = true")
        if tiled["solve_blake3"] == baseline["solve_blake3"]:
            raise ValueError("covariance contraction schedule did not reach Solve")
        check["tiled"] = candidates["tiled"] = variants["tiled"] = tiled
    if limits["objective"] == "preference" and "tiled" in candidates:
        candidates = {"tiled": candidates["tiled"], **candidates}
    margins = check["assessment"] = {
        name: assessment(result, limits)
        for name, result in {**results, **variants}.items()
    }
    lines = [
        "Remaining bytes after each step (negative exceeds limit, ? unknown)",
        "kernel          flash  scratch    stack      RAM",
    ]
    for name, entry in margins.items():
        row_text = " ".join(
            str(v if v is not None else "?").rjust(8)
            for v in entry["headroom"].values()
        )
        lines.append(f"{name:<12}{row_text}   {'fit' if entry['fits'] else 'excluded'}")
    table = "\n".join(lines) + "\n"
    print(table, flush=True)
    with (args.output / "summary.txt").open("a") as stream:
        stream.write(table)
    if "tiled" in candidates:
        print_tiled(args.output, candidates["tiled"])
    # Let Rumoca reject impossible budgets. Independently check its decision
    # and the selected program's linked bytes, including any helper changes.
    actual = compile_target("scheduled", schedule(limits, candidates))
    feasible = [k for k, v in candidates.items() if assessment(v, limits)["fits"]]
    if not feasible:
        raise ValueError("compiler accepted impossible resource limits")
    winner = (
        feasible[0]
        if limits["objective"] == "preference"
        else min(feasible, key=lambda k: observed(candidates[k])[limits["objective"]])
    )
    expected = candidates[winner]
    if (
        actual["solve_blake3"] != expected["solve_blake3"]
        or actual["arm"]["step_sha256"] != expected["arm"]["step_sha256"]
        or actual["sources"] != expected["sources"]
        or observed(actual) != observed(expected)
        or not assessment(actual, limits)["fits"]
    ):
        raise ValueError("selected Solve or linked resource evidence differs")
    check["selected"] = winner
    check["verified"] = actual
    with (args.output / "summary.txt").open("a") as stream:
        print(
            f"Verified Rumoca policy {winner}. Same step ELF for inline none/all: {check['identical_step_elf']}.",
            file=stream,
        )
    print("Verified scheduled Rumoca policy", winner, flush=True)
