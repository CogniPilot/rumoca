"""Capture the actual CUDA graph nodes for one SONIC 089 physics step."""

import argparse
import ctypes
import hashlib
import json
from pathlib import Path
import sqlite3
import subprocess
import sys

import mujoco_warp as mjw
from mujoco_warp._src.types import DeterminismType
import warp as wp

from cuda_replay import Kernel, write_graph_dot
from reference import GPU_PACKAGES, check_gpu_versions, gpu_data, load, start_state


def fixture_metadata(model, initial, gpu_model):
    source = Path(mjw.__file__).parent / "_src"
    branch_start = gpu_model.body_branch_start.numpy().tolist()
    return {
        "packages": GPU_PACKAGES,
        "warp_sources": {
            path.name: hashlib.sha256(path.read_bytes()).hexdigest()
            for path in sorted(source.glob("*.py")) if not path.stem.endswith("_test")
        },
        "dt": model.opt.timestep,
        "integrator": int(model.opt.integrator),
        "solver": int(model.opt.solver),
        "iterations": model.opt.iterations,
        "line_search_iterations": model.opt.ls_iterations,
        "cone": int(model.opt.cone),
        "determinism": int(gpu_model.opt.deterministic),
        "sparse": bool(gpu_model.is_sparse),
        "positions": model.nq,
        "velocities": model.nv,
        "bodies": model.nbody,
        "branches": gpu_model.nbranch,
        "branch_lengths": [end - start for start, end in zip(branch_start, branch_start[1:])],
        "geometries": model.ngeom,
        "equalities": model.neq,
        "inertia_tiles": [
            {"width": tile.size, "blocks": tile.adr.size, "indexed": bool(tile.elemid.size)}
            for tile in gpu_model.M_tiles
        ],
        "initial_contacts_per_world": initial.ncon,
        "cuda_sm": wp.get_device().arch,
        "cuda_toolkit_version": wp.get_cuda_toolkit_version(),
        "cuda_driver_version": wp.get_cuda_driver_version(),
        "gpu": wp.get_device().name,
    }


def run_step(xml, scene, worlds, output, deterministic):
    check_gpu_versions()
    wp.config.kernel_cache_dir = str(output / "warp-cache")
    model = load(xml)
    initial = start_state(model, scene)
    with wp.ScopedDevice("cuda:0"):
        gpu_model, data = gpu_data(model, initial, worlds)
        if deterministic:
            gpu_model.opt.deterministic = DeterminismType.ALL
        with wp.ScopedCapture() as capture:
            mjw.step(gpu_model, data)
        wp.capture_launch(capture.graph)
        wp.synchronize()
        del capture
        gpu_model, data = gpu_data(model, initial, worlds)
        if deterministic:
            gpu_model.opt.deterministic = DeterminismType.ALL
        with wp.ScopedCapture() as capture:
            mjw.step(gpu_model, data)
        wp.synchronize()
        driver = ctypes.CDLL("libcuda.so.1")
        write_graph_dot(capture.graph, output / f"{scene}.dot")
        if driver.cuProfilerStart() != 0:
            raise RuntimeError("CUDA profiler failed to start")
        wp.capture_launch(capture.graph)
        wp.synchronize()
        if driver.cuProfilerStop() != 0:
            raise RuntimeError("CUDA profiler failed to stop")
        print(json.dumps({"fixture": fixture_metadata(model, initial, gpu_model)}))


def read_nodes(filename):
    with sqlite3.connect(f"{filename.as_uri()}?mode=ro", uri=True) as database:
        database.row_factory = sqlite3.Row
        rows = database.execute("""
            SELECT name.value AS kernel, k.start AS start_ns, k.end AS end_ns,
                   k.gridX, k.gridY, k.gridZ, k.blockX, k.blockY, k.blockZ,
                   k.staticSharedMemory, k.dynamicSharedMemory,
                   k.localMemoryPerThread, k.registersPerThread,
                   k.streamId, k.graphNodeId
            FROM CUPTI_ACTIVITY_KIND_KERNEL AS k
            JOIN StringIds AS name ON k.demangledName = name.id
            ORDER BY k.start, k.end, k.streamId, k.graphNodeId
        """).fetchall()
    if not rows or any(row["graphNodeId"] in (None, 0) for row in rows):
        raise RuntimeError("Expected kernel records from a single CUDA graph replay")
    nodes = []
    time_origin = rows[0]["start_ns"]
    for row in rows:
        node = dict(row)
        node["duration_ns"] = node.pop("end_ns") - node["start_ns"]
        node["start_ns"] -= time_origin
        nodes.append(node)
    return nodes


def module_artifacts(cache, nodes, arch):
    symbols = {node["kernel"] for node in nodes}
    modules = []
    with wp.ScopedDevice("cuda:0"):
        if wp.get_device().arch != arch:
            raise RuntimeError("The report requires driver attributes from the captured architecture")
        for meta in sorted(cache.rglob("wp_*.meta")):
            metadata = json.loads(meta.read_text())
            matched = sorted(symbol for symbol in symbols if f"{symbol}_smem_bytes" in metadata)
            if not matched:
                continue
            source, cubin = meta.with_suffix(".cu"), meta.with_suffix(f".sm{arch}.cubin")
            kernel = Kernel(cubin, matched[0])
            try:
                attributes = {name: kernel.resources(kernel.entry(name)) for name in matched}
            finally:
                kernel.close()
            modules.append({
                "kernels": matched,
                "driver_resources": attributes,
                "files": {
                    str(path.relative_to(cache)): hashlib.sha256(path.read_bytes()).hexdigest()
                    for path in (source, cubin)
                },
            })
    return modules


def profile(args):
    output = args.output.resolve()
    output.mkdir(exist_ok=True)
    prefix = output / args.scene
    if any(output.glob(f"{args.scene}.*")):
        raise RuntimeError(f"A capture already exists for {args.scene} in {output}")
    command = [
        args.nsys, "profile", "--trace=cuda", "--sample=none", "--cpuctxsw=none",
        "--capture-range=cudaProfilerApi", "--capture-range-end=stop",
        "--cuda-graph-trace=node", "--export=sqlite", "-o", str(prefix),
        sys.executable, str(Path(__file__).resolve()), str(args.xml), args.scene,
        str(output), "--worlds", str(args.worlds), "--capture",
    ]
    if args.deterministic:
        command.append("--deterministic")
    with prefix.with_suffix(".log").open("w") as log:
        subprocess.run(command, stdout=log, stderr=subprocess.STDOUT, check=True)
    metadata, = [
        json.loads(line)["fixture"]
        for line in prefix.with_suffix(".log").read_text().splitlines()
        if line.startswith('{"fixture":')
    ]
    nodes = read_nodes(prefix.with_suffix(".sqlite"))
    modules = module_artifacts(output / "warp-cache", nodes, metadata["cuda_sm"])
    matched = {symbol for module in modules for symbol in module["kernels"]}
    report = {
        "model_sha256": hashlib.sha256(args.xml.read_bytes()).hexdigest(),
        "scene": args.scene,
        "worlds": args.worlds,
        "fixture": metadata,
        "kernel_launches": nodes,
        "warp_modules": modules,
        "kernels_without_warp_module": sorted({node["kernel"] for node in nodes} - matched),
    }
    prefix.with_suffix(".json").write_text(json.dumps(report, indent=2) + "\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("xml", type=Path)
    parser.add_argument("scene", choices=("free", "collision"))
    parser.add_argument("output", type=Path)
    parser.add_argument("--worlds", type=int, default=1024)
    parser.add_argument("--deterministic", action="store_true")
    parser.add_argument("--nsys", default="nsys")
    parser.add_argument("--capture", action="store_true", help=argparse.SUPPRESS)
    args = parser.parse_args()
    args.xml = args.xml.resolve()
    if args.worlds < 1:
        parser.error("--worlds must be positive")
    if args.capture:
        run_step(args.xml, args.scene, args.worlds, args.output.resolve(), args.deterministic)
    else:
        profile(args)


if __name__ == "__main__":
    main()
