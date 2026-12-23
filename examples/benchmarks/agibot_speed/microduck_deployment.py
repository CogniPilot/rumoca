"""Capture the pinned MicroDuck Warp replay, including every kernel and its cubin."""

import argparse
from contextlib import ExitStack, contextmanager
import ctypes
import hashlib
import json
from pathlib import Path
import runpy
import subprocess
import sys

import mujoco
from mujoco_warp._src.types import DeterminismType
import numpy as np
import warp as wp

from contact_order_warp import ContactOrderStage, contact_row_rank_probe
from cuda_replay import check_cuda, write_graph_dot
from microduck_euler_warp import replace_euler
from reference import check_gpu_versions
from warp_deployment import fixture_metadata, module_artifacts, read_nodes

SOURCE = Path(__file__).resolve()
REPLAY = SOURCE.parents[1] / "microduck_gate" / "warp_replay.py"
FIELDS = ("time", "qpos", "qvel", "qacc", "qacc_warmstart", "nacon")
CONTACT_FIELDS = ("worldid", "geom", "dim", "pos", "frame", "dist", "efc_address")
ROW_FIELDS = ("type", "id", "pos", "vel", "D", "aref", "force", "J")


def replay_fields(data, ordering=None):
    values = {field: getattr(data, field).numpy() for field in FIELDS}
    if ordering is None:
        return values
    count = min(int(values["nacon"][0]), data.naconmax)
    for field in CONTACT_FIELDS:
        values[f"contact.{field}"] = getattr(data.contact, field).numpy()[:count].copy()
    values["nefc"] = data.nefc.numpy()
    live = np.arange(data.njmax) < values["nefc"][:, None]
    for field in ROW_FIELDS:
        rows = getattr(data.efc, field).numpy()[:, :data.njmax]
        values[f"efc.{field}"] = rows[live]
    return values


def compare_fields(scene, data, expected, step):
    compared = 0
    for field, baseline in expected.items():
        actual = data[field]
        np.testing.assert_array_equal(actual.view(np.uint32), baseline.view(np.uint32),
                                      err_msg=f"MicroDuck {scene} substitution changed {field} at step {step}")
        compared += baseline.size
    return compared


@contextmanager
def replacements(euler, ordering, ticks):
    with ExitStack() as stack:
        if euler is not None:
            stack.enter_context(replace_euler(euler, ticks))
        if ordering is not None:
            stack.enter_context(ordering.replace())
        yield


def verify_rollout(scene, data, reset, advance, euler, ordering, ticks):
    expected = []
    reset()
    for tick in range(ticks):
        advance(tick)
        expected.append(replay_fields(data, ordering))
    reset()
    compared = 0
    with replacements(euler, ordering, ticks):
        for tick, baseline in enumerate(expected):
            advance(tick)
            compared += compare_fields(scene, replay_fields(data, ordering), baseline, tick + 1)
    return compared


def capture(scene, output, args):
    check_gpu_versions()
    wp.config.kernel_cache_dir = str(output / "warp-cache")
    workload = runpy.run_path(str(REPLAY))
    with workload["workload"](scene) as (model, gpu, data, reset, advance):
        if args.deterministic:
            gpu.opt.deterministic = DeterminismType.ALL
        ordering = None
        if args.contact_order is not None:
            report = json.loads(args.order_reference.read_text())
            if (
                report["scene"] != scene or report["worlds"] != workload["WORLDS"]
                or report["fixture"]["determinism"] != int(gpu.opt.deterministic)
            ):
                raise RuntimeError("The contact-order reference must capture the same deterministic workload")
            ordering = ContactOrderStage(gpu, data, args.contact_order, report, args.constraint_primary)
            contact_row_rank_probe(data)
        ticks = workload["TICKS"]
        reset()
        with wp.ScopedCapture() as reference_graph:
            for tick in range(ticks):
                advance(tick)
        wp.capture_launch(reference_graph.graph)
        wp.synchronize()
        graph = reference_graph
        verified_values = 0
        verified_fields = ()
        if args.euler_preamble is not None or ordering is not None:
            expected = replay_fields(data, ordering)
            verified_fields = tuple(expected)
            verified_values = verify_rollout(scene, data, reset, advance, args.euler_preamble, ordering, ticks)
            reset()
            with wp.ScopedCapture() as graph, replacements(args.euler_preamble, ordering, ticks):
                for tick in range(ticks):
                    advance(tick)
            wp.capture_launch(graph.graph)
            wp.synchronize()
            compare_fields(scene, replay_fields(data, ordering), expected, ticks)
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
                              verified_fields=verified_fields,
                              bit_exact_rollout_values=verified_values)), flush=True)


def profile(scene, output, args):
    output.mkdir(exist_ok=True)
    prefix = output / scene
    if any(output.glob(f"{scene}.*")):
        raise RuntimeError(f"A capture already exists for {scene} in {output}")
    command = [
        args.nsys, "profile", "--trace=cuda", "--sample=none", "--cpuctxsw=none",
        "--capture-range=cudaProfilerApi", "--capture-range-end=stop",
        "--cuda-graph-trace=node", "--export=sqlite", "-o", str(prefix),
        sys.executable, str(SOURCE), scene, str(output), "--capture",
    ]
    for name in ("euler_preamble", "contact_order", "constraint_primary", "order_reference"):
        option = getattr(args, name)
        if option is not None:
            command += ["--" + name.replace("_", "-"), str(option.resolve())]
    if args.deterministic:
        command.append("--deterministic")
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
    for name in ("euler_preamble", "contact_order", "constraint_primary", "order_reference"):
        option = getattr(args, name)
        if option is not None:
            report[f"{name}_sha256"] = hashlib.sha256(option.read_bytes()).hexdigest()
    prefix.with_suffix(".json").write_text(json.dumps(report, indent=2) + "\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("scene", choices=("free", "contact"))
    parser.add_argument("output", type=Path)
    parser.add_argument("--nsys", default="nsys")
    parser.add_argument("--euler-preamble", type=Path)
    parser.add_argument("--deterministic", action="store_true")
    parser.add_argument("--contact-order", type=Path)
    parser.add_argument("--constraint-primary", type=Path)
    parser.add_argument("--order-reference", type=Path, help="Stock deterministic contact deployment report")
    parser.add_argument("--capture", action="store_true", help=argparse.SUPPRESS)
    args = parser.parse_args()
    output = args.output.resolve()
    order_options = (args.contact_order, args.constraint_primary, args.order_reference)
    if any(order_options) and (not all(order_options) or not args.deterministic or args.scene != "contact"):
        parser.error("Contact ordering requires all three order options on the deterministic contact workload")
    if args.capture:
        capture(args.scene, output, args)
    else:
        profile(args.scene, output, args)


if __name__ == "__main__":
    main()
