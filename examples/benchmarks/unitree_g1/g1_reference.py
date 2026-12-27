# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation
"""Sampling and binary interchange shared by the external G1 reference adapters."""

import csv
import hashlib
import os
from pathlib import Path
from unittest.mock import patch

import numpy as np

import common  # Pinned NablaEngine scripts/paper_bench directory on the adapter's path.


CASE_LISTS = ("free,mf_s0,mf_s1", "free,mf_s2,mf_s3")
INPUTS = {"q": 36, "v": 35, "w": 35, "u": 29, "friction": 1, "com": 3}
OUTPUTS = {"next_q": 36, "next_v": 35, "next_w": 35, "info": 4}


def write_ticks(folder, states, stats):
    """Post-step q, v, next warm start and Newton/contact/row/limit counts per tick."""
    q, v, warm = (np.asarray(a) for a in states)
    n = len(q)
    if (q.shape != (n, 4, 36) or v.shape != (n, 4, 35) or warm.shape != v.shape
            or stats.shape != (n, 4, 4) or np.any(stats < 0)
            or not np.array_equal(stats, np.floor(stats)) or np.any(stats[..., 0] > 10)
            or np.any(stats[..., 2] < stats[..., 3])):
        raise ValueError("Invalid per-tick G1 diagnostic")
    ticks = np.concatenate((q, v, warm, stats), axis=-1).astype("<f4")
    if not np.isfinite(ticks).all() or (folder.name == "free" and np.any(stats[..., 1:])):
        raise ValueError(f"Bad G1 trajectory in {folder.name}")
    ticks.tofile(folder / "ticks.bin")
    print(f"{folder.name} total constraints by tick {stats[...,2].sum(axis=0)}, "
          f"joint limits {stats[...,3].sum(axis=0)}", flush=True)


def write_tsv(path, header, rows):
    with path.open("w", encoding="utf-8", newline="") as f:
        writer = csv.writer(f, delimiter="\t", lineterminator="\n")
        writer.writerow(header)
        writer.writerows(rows)


def digest(path):
    with Path(path).open("rb") as f:
        return hashlib.file_digest(f, "sha256").hexdigest()


def provenance(output, worlds, gpu, adapter, packages, settings):
    env = common.basic_env(packages)
    data = {
        "worlds": worlds, "iterations": 10, "substeps": 4,
        "device_sha256": hashlib.sha256(os.environ["CUDA_VISIBLE_DEVICES"].encode()).hexdigest(),
        "python": env["python"], "cpu": env["cpu"]["model"], "gpu": gpu,
        "adapter_sha256": digest(adapter), "helper_sha256": digest(__file__),
        "protocol_sha256": digest(common.__file__),
        "model_sha256": digest(common.FIXTURES / "g1_train.mjb"),
        "metadata_sha256": digest(common.FIXTURES / "g1_meta.json"),
        **settings,
    }
    for key in ("packages", "gpu", "env"):
        data.update({f"{key}.{k}": v for k, v in (env[key] or {}).items()})
    write_tsv(output / "provenance.tsv", ("key", "value"), sorted(data.items()))
    files = sorted(p for p in output.glob("*/*") if p.suffix in (".bin", ".tsv"))
    files.append(output / "provenance.tsv")
    if "warp.boundaries" in data:
        files.append(output / "contact_boundaries.tsv")
    write_tsv(output / "sha256.tsv", ("path", "sha256"),
              ((p.relative_to(output).as_posix(), digest(p)) for p in files))


def sample(submit, sync):
    """Observe the retained calls before the paper kit rounds them to 5 decimals in ms."""
    retained = []
    summarize = common.stats_ms

    def record(seconds):
        retained.extend(seconds)
        return summarize(seconds)

    # Only the summary callback runs through this hook, after synchronization.
    with patch.object(common, "stats_ms", record):
        timing = common.timeit(submit, sync, latency=10)
    seconds = np.asarray(retained, dtype="<f8")
    if (timing["kept_rounds"] != 5 or seconds.shape != (5,)
            or not np.isfinite(seconds).all() or np.any(seconds <= 0)
            or not 1 <= timing["n"] <= 200 or timing["warmup_calls"] < common.WARM_CALLS
            or not common.WARM_S <= timing["warmup_s"] < float("inf")
            or timing["ms"] != summarize(seconds)):
        raise ValueError("Invalid G1 forward timing")
    return seconds, timing


def fields(values, layout, worlds):
    arrays = {}
    for key, value in zip(layout, values, strict=True):
        array = np.asarray(value, dtype="<f4", order="C")
        expected = (worlds,) if layout[key] == 1 else (worlds, layout[key])
        if array.shape != expected or not np.isfinite(array).all():
            raise ValueError(f"Invalid {key}, expected finite values of shape {expected}")
        arrays[key] = array
    return arrays


def write_case(folder, worlds, host, results, rounds, timing):
    arrays = fields(host, INPUTS, worlds) | fields(results, OUTPUTS, worlds)
    info = arrays["info"]
    if (np.any(info[:, 3]) or np.any(info < 0) or np.any(info[:, 0] > 10)
            or not np.array_equal(info, np.floor(info))):
        raise ValueError(f"Invalid diagnostic output for {folder.name}")
    if folder.name == "free" and np.any(info[:, 1:3]):
        raise ValueError("Unexpected contact or constraint in lifted home pose")
    folder.mkdir(parents=True)
    for key, array in arrays.items():
        array.tofile(folder / f"{key}.bin")
    seconds = float(np.median(rounds))
    np.array([seconds], dtype="<f8").tofile(folder / "seconds.bin")
    rounds.tofile(folder / "rounds.bin")
    write_tsv(folder / "timing.tsv",
              ("round", "seconds_per_call", "calls_per_round", "warmup_calls", "warmup_s"),
              ((i, float(t), timing["n"], timing["warmup_calls"], timing["warmup_s"])
               for i, t in enumerate(rounds, 1)))
    print(f"{folder.name} B={worlds} forward={seconds*1000:.5f} ms, {worlds/seconds:.1f} control steps/s, "
          f"mean iterations={info[:, 0].mean():.3f}, mean contacts={info[:, 1].mean():.3f}, "
          f"max rows={info[:, 2].max()}, unsupported=0", flush=True)
