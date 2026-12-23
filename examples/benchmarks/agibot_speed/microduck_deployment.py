"""Capture the pinned MicroDuck Warp replay, including every kernel and its cubin."""

import argparse
import ctypes
import hashlib
import json
from pathlib import Path
import runpy
import subprocess
import sys

import mujoco
import numpy as np
import warp as wp

from cuda_replay import check_cuda, write_graph_dot
from microduck_euler_warp import replace_euler
from reference import check_gpu_versions
from warp_deployment import fixture_metadata, module_artifacts, read_nodes

SOURCE = Path(__file__).resolve()
REPLAY = SOURCE.parents[1] / "microduck_gate" / "warp_replay.py"
FIELDS = ("time", "qpos", "qvel", "qacc", "qacc_warmstart", "nacon")


def replay_fields(data):
    return [getattr(data, field).numpy() for field in FIELDS]


def compare_fields(scene, data, expected, step):
    compared = 0
    for field, actual, baseline in zip(FIELDS, replay_fields(data), expected, strict=True):
        np.testing.assert_array_equal(actual.view(np.uint32), baseline.view(np.uint32),
                                      err_msg=f"MicroDuck {scene} Euler substitution changed {field} at step {step}")
        compared += baseline.size
    return compared


def verify_rollout(scene, data, reset, advance, preamble, ticks):
    expected = []
    reset()
    for tick in range(ticks):
        advance(tick)
        expected.append(replay_fields(data))
    reset()
    compared = 0
    with replace_euler(preamble, ticks):
        for tick, baseline in enumerate(expected):
            advance(tick)
            compared += compare_fields(scene, data, baseline, tick + 1)
    return compared


def capture(scene, output, euler_preamble):
    check_gpu_versions()
    wp.config.kernel_cache_dir = str(output / "warp-cache")
    workload = runpy.run_path(str(REPLAY))
    with workload["workload"](scene) as (model, gpu, data, reset, advance):
        ticks = workload["TICKS"]
        reset()
        with wp.ScopedCapture() as reference_graph:
            for tick in range(ticks):
                advance(tick)
        wp.capture_launch(reference_graph.graph)
        wp.synchronize()
        graph = reference_graph
        verified_values = 0
        if euler_preamble is not None:
            expected = replay_fields(data)
            verified_values = verify_rollout(scene, data, reset, advance, euler_preamble, ticks)
            reset()
            with wp.ScopedCapture() as graph, replace_euler(euler_preamble, ticks):
                for tick in range(ticks):
                    advance(tick)
            wp.capture_launch(graph.graph)
            wp.synchronize()
            compare_fields(scene, data, expected, ticks)
        reset()
        wp.synchronize()
        initial = mujoco.MjData(model)
        initial.qpos[:] = data.qpos.numpy()[0]
        mujoco.mj_forward(model, initial)
        write_graph_dot(graph.graph, output / f"{scene}.dot")
        driver = ctypes.CDLL("libcuda.so.1")
        check_cuda(driver.cuProfilerStart(), "start MicroDuck profiler")
        wp.capture_launch(graph.graph)
        wp.synchronize()
        check_cuda(driver.cuProfilerStop(), "stop MicroDuck profiler")
        print(json.dumps(dict(fixture=fixture_metadata(model, initial, gpu),
                              worlds=workload["WORLDS"], steps=ticks,
                              verified_fields=FIELDS if euler_preamble is not None else (),
                              bit_exact_rollout_values=verified_values)), flush=True)


def profile(scene, output, nsys, euler_preamble):
    output.mkdir(exist_ok=True)
    prefix = output / scene
    if any(output.glob(f"{scene}.*")):
        raise RuntimeError(f"A capture already exists for {scene} in {output}")
    command = [
        nsys, "profile", "--trace=cuda", "--sample=none", "--cpuctxsw=none",
        "--capture-range=cudaProfilerApi", "--capture-range-end=stop",
        "--cuda-graph-trace=node", "--export=sqlite", "-o", str(prefix),
        sys.executable, str(SOURCE), scene, str(output), "--capture",
    ]
    if euler_preamble is not None:
        command += ["--euler-preamble", str(euler_preamble)]
    log_path = prefix.with_suffix(".log")
    with log_path.open("w") as log:
        subprocess.run(command, stdout=log, stderr=subprocess.STDOUT, check=True)
    report, = [json.loads(line) for line in log_path.read_text().splitlines() if line.startswith('{"fixture":')]
    nodes = read_nodes(prefix.with_suffix(".sqlite"))
    modules = module_artifacts(output / "warp-cache", nodes, report["fixture"]["cuda_sm"])
    matched = {symbol for module in modules for symbol in module["kernels"]}
    benchmark = "MuJoCoMicroDuckFree" if scene == "free" else "MuJoCoMicroDuckCollision"
    root = SOURCE.parents[3]
    inputs = (
        REPLAY, REPLAY.parent / "fixture/free.xml", REPLAY.parent / "fixture/commands.f32",
        root / "modelica/Rumoca/Benchmarks/MuJoCo/Examples" / f"{benchmark}.mo",
    )
    report.update(scene=scene, kernel_launches=nodes, warp_modules=modules,
                  source_sha256={str(path.relative_to(root)): hashlib.sha256(path.read_bytes()).hexdigest()
                                 for path in inputs},
                  kernels_without_warp_module=sorted({node["kernel"] for node in nodes} - matched))
    if euler_preamble is not None:
        report["euler_preamble_sha256"] = hashlib.sha256(euler_preamble.read_bytes()).hexdigest()
    prefix.with_suffix(".json").write_text(json.dumps(report, indent=2) + "\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("scene", choices=("free", "contact"))
    parser.add_argument("output", type=Path)
    parser.add_argument("--nsys", default="nsys")
    parser.add_argument("--euler-preamble", type=Path)
    parser.add_argument("--capture", action="store_true", help=argparse.SUPPRESS)
    args = parser.parse_args()
    output = args.output.resolve()
    preamble = args.euler_preamble.resolve() if args.euler_preamble is not None else None
    if args.capture:
        capture(args.scene, output, preamble)
    else:
        profile(args.scene, output, args.nsys, preamble)


if __name__ == "__main__":
    main()
