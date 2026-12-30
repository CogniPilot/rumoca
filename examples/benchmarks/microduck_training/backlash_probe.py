"""Replay isolated or consecutive native stages on pinned MicroDuck inputs.

This checks stage agreement only. Isolated calls use measured inputs. A chain
including Newton passes its own acceleration and Ma to the integration stage.
"""

# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

import argparse
import ctypes
import json
import math
from pathlib import Path

import numpy as np
import torch

import backlash_rows
from backlash_bindings import ADVANCED, DATA, IMPLICIT, MOVING, OUTPUTS, TRAINING_STAGES, Bindings
from backlash_broadphase import allocate, candidates, canonical
from backlash_witnesses import NARROW, witness_fields


def _tensor(path):
    return torch.from_numpy(np.load(path, allow_pickle=False)).cuda()


def load_frame(folder, tick):
    model = {p.stem[2:]: _tensor(p) for p in sorted(folder.glob("m_*.npy"))}
    data = {key: _tensor(folder / f"d{tick}_{key}.npy") for key in DATA}
    for key, count in MOVING.items():
        data[key] = data[key][:, -count:].contiguous()
    for key, source in zip(IMPLICIT, ("qM", "qLD", "qLDiagInv", "qvel"), strict=True):
        data[key] = torch.empty_like(data[source])
    data["status"] = torch.zeros(1, device="cuda", dtype=torch.int32)
    return Bindings(model, data)


def run_probe(library, build, stage_names, bindings, *, workers=None, timing=None, reset_weights=False):
    """Call outside timings. The returned graph is deliberately short-lived."""
    stream = torch.cuda.current_stream()
    if not stream.cuda_stream:
        raise ValueError("replay requires an explicit CUDA stream")
    request = bindings.request(build, stage_names)
    if reset_weights:
        if tuple(stage_names) != ("kinematics", "inertia"):
            raise ValueError("Rest weights require just kinematics and inertia")
        request["reset_weights"] = True
    if workers is not None:
        request["workers"] = workers
    if timing is not None:
        request["timing"] = timing
    launch = ctypes.CDLL(str(library.resolve(strict=True))).rumoca_backlash_probe
    launch.argtypes = [ctypes.c_char_p, ctypes.c_void_p]
    launch.restype = ctypes.c_int
    code = launch(json.dumps(request).encode(), stream.cuda_stream)
    status = int(bindings.data["status"].item())
    if code or status:
        raise RuntimeError(f"native probe rejected, host={code} device={status}")


def compare(actual, expected):
    if actual.shape != expected.shape or expected.dtype != np.float32 or actual.dtype != np.float32:
        raise ValueError("reference and result must have the same binary32 layout")
    if not np.isfinite(actual).all() or not np.isfinite(expected).all():
        raise ValueError("nonfinite result or reference")
    difference = actual.astype(np.float64) - expected
    denominator = np.linalg.norm(expected.astype(np.float64))
    norm = np.linalg.norm(difference)
    return dict(
        values=int(actual.size),
        unequal_bits=int(np.count_nonzero(actual.view(np.uint32) != expected.view(np.uint32))),
        maximum_abs=float(np.abs(difference).max(initial=0.0)),
        relative_l2=float(norm / denominator if denominator else norm),
    )


def _tick(args, tick, selection):
    bindings = load_frame(args.fixture, tick)
    expected = {}
    contacts = any(name in selection for name in NARROW)
    for stage in selection:
        if stage == "broadphase":
            allocate(bindings, contacts=contacts)
            continue
        if stage in NARROW or stage in ("constraint", "newton", "sensors"):
            continue
        for key in OUTPUTS[stage]:
            value = bindings.data[key]
            if key in ADVANCED + IMPLICIT:
                expected[key] = np.load(args.fixture / f"after{tick}_{key}.npy")
            else:
                expected[key] = value.cpu().numpy()
            # Poison write-only destinations so stale input cannot pass the check.
            if key not in ADVANCED:
                value.fill_(float("nan"))
    check_rows = "constraint" in selection or "newton" in selection
    if check_rows:
        rows = backlash_rows.prepare(args.fixture, tick, selection, bindings)
    if "sensors" in selection:
        expected["sensordata"] = backlash_rows.prepare_sensors(args.fixture, tick, selection, bindings)
    run_probe(args.library, args.build, selection, bindings)
    results = {
        key: compare(bindings.data[key].cpu().numpy(), reference)
        for key, reference in expected.items()
    }
    if "broadphase" in selection:
        actual = candidates(bindings.data)
        expected = canonical(np.load(args.fixture / f"d{tick}_candidates.npy"),
                             len(bindings.data["geom_xpos"]))
        if not np.array_equal(actual, expected):
            raise ValueError(f"Different broadphase candidates at tick {tick}")
        results["candidates"] = dict(values=actual.size, unequal_bits=0, maximum_abs=0, relative_l2=0)
    if contacts:
        for key, actual, target in witness_fields(args.fixture, tick, selection, bindings):
            results[key] = compare(actual, target)
    if check_rows:
        for key, actual, target in backlash_rows.fields(bindings.data, rows, selection):
            results[key] = compare(actual, target)
    return results


def check(args):
    meta = json.loads((args.fixture / "capture.json").read_text())
    if not math.isfinite(args.tolerance) or args.tolerance < 0:
        raise ValueError("invalid relative L2 tolerance")
    stages = args.stages.split(",")
    if stages != [key for key in TRAINING_STAGES if key in stages] or not stages:
        raise ValueError("select each known stage at most once, in execution order")
    if "integration" in stages and meta["mode"] != "step":
        raise ValueError("integration requires --mode step")
    if "broadphase" not in stages and any(s in NARROW for s in stages):
        raise ValueError("narrowphase requires broadphase")
    if "broadphase" in stages and "constraint" in stages and not set(NARROW).issubset(stages):
        raise ValueError("chained contact constraints require all narrowphase stages")
    if ("sensors" in stages and ("broadphase" in stages or "constraint" in stages)
            and not {"constraint", "newton"}.issubset(stages)):
        raise ValueError("sensor checks with newly assembled contacts also require their native solve")
    if meta["frames"] < 1 or len(meta["counts"]) != meta["frames"]:
        raise ValueError("incomplete fixture")
    groups = [["broadphase", name] if name in NARROW else [name] for name in stages]
    if stages not in groups:
        groups.append(stages)
    report = dict(passed=True, tolerance=args.tolerance, bitwise=args.bitwise, groups={})
    with torch.cuda.stream(torch.cuda.Stream()):
        for selection in groups:
            rows = [_tick(args, tick, selection) for tick in range(meta["frames"])]
            report["groups"][",".join(selection)] = rows
            for key in rows[0]:
                worst = max(row[key]["relative_l2"] for row in rows)
                bits = sum(row[key]["unequal_bits"] for row in rows)
                count = sum(row[key]["values"] for row in rows)
                print("+".join(selection), key, f"bit mismatches {bits}/{count}  max rel L2 {worst:.6g}")
                if worst > args.tolerance or (args.bitwise and bits):
                    report["passed"] = False
    args.out.write_text(json.dumps(report, indent=2, allow_nan=False) + "\n")
    if not report["passed"]:
        raise SystemExit("native stage mismatch")


def contiguous_inputs(path, tick):
    """Reject a fixture containing any reset or state injection between steps."""
    if tick:
        for name in ADVANCED:
            before = np.load(path / f"d{tick}_{name}.npy", allow_pickle=False)
            after = np.load(path / f"after{tick-1}_{name}.npy", allow_pickle=False)
            if not np.array_equal(before, after):
                raise ValueError(f"Nonconsecutive reference {name} at tick {tick}")
    return {key: np.load(path / f"d{tick}_{key}.npy", allow_pickle=False)
            for key in ("ctrl", "qfrc_applied", "xfrc_applied")}


def rollout(args):
    """Initialize once, then advance with only exogenous controls and forces."""
    from backlash_constraint import allocate as rows
    from backlash_newton import allocate as solver
    from backlash_witnesses import actual_contacts, reference_contacts

    meta = json.loads((args.fixture / "capture.json").read_text())
    if (meta["mode"] != "step" or meta["frames"] < 2 or len(meta["counts"]) != meta["frames"]
            or not math.isfinite(args.tolerance) or args.tolerance < 0):
        raise ValueError("Expected consecutive steps and a finite nonnegative tolerance")
    report = dict(passed=True, tolerance=args.tolerance, ticks=[])
    with torch.cuda.stream(torch.cuda.Stream()):
        b = load_frame(args.fixture, 0)
        allocate(b, contacts=True)
        rows(b)
        solver(b)
        b.data["sensordata"] = b.data["qvel"].new_empty((meta["worlds"], 28))
        kinds = b.model["geom_type"].cpu().numpy()
        for tick in range(meta["frames"]):
            for key, source in contiguous_inputs(args.fixture, tick).items():
                b.data[key].copy_(torch.from_numpy(source))
            run_probe(args.library, args.build, TRAINING_STAGES, b)
            reference, _ = reference_contacts(args.fixture, tick, NARROW, kinds, meta["worlds"])
            actual, _ = actual_contacts(b.data)
            matches = np.array_equal(reference, actual)
            fields = {}
            for name in [*ADVANCED, "sensordata"]:
                prefix = "d" if name == "sensordata" else "after"
                target = np.load(args.fixture / f"{prefix}{tick}_{name}.npy", allow_pickle=False)
                fields[name] = compare(b.data[name].cpu().numpy(), target)
            worst = max(row["relative_l2"] for row in fields.values())
            report["passed"] &= matches and worst <= args.tolerance
            report["ticks"].append(dict(contact_ids_equal=matches, contacts=len(actual), fields=fields))
            print(tick, f"contacts {len(actual)}/{len(reference)}, max rel L2 {worst:.6g}")
    args.out.write_text(json.dumps(report, indent=2, allow_nan=False) + "\n")
    if not report["passed"]:
        raise SystemExit("native rollout mismatch")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="action", required=True)
    capture = commands.add_parser("capture")
    capture.add_argument("--bundle", type=Path, required=True)
    capture.add_argument("--out", type=Path, required=True)
    capture.add_argument("--worlds", type=int, default=4)
    capture.add_argument("--frames", type=int, default=4)
    capture.add_argument("--seed", type=int, default=726)
    capture.add_argument("--mode", choices=["forward", "step"], default="forward")
    replay = commands.add_parser("check")
    for cmd in (replay, commands.add_parser("rollout")):
        for name in ("library", "build", "fixture", "out"):
            cmd.add_argument("--" + name, type=Path, required=True)
        cmd.add_argument("--tolerance", type=float, default=1e-6)
    replay.add_argument("--stages", default="kinematics,forces,inertia")
    replay.add_argument("--bitwise", action="store_true")
    args = parser.parse_args()
    if args.action == "capture":
        from backlash_capture import capture as capture_reference

        capture_reference(args)
    elif args.action == "rollout":
        rollout(args)
    else:
        check(args)


if __name__ == "__main__":
    main()
