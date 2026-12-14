# SPDX-License-Identifier: Apache-2.0
"""Time ACA01 cold processes and changed-load requests on one pinned Linux CPU."""

import argparse
import gc
import json
import math
import os
from pathlib import Path
import subprocess
import time

OUTPUTS = ["tipDisplacement", "tipRotation", "rootMoment"]
EI = 70e9 * 3.33333333333e-9


def send(process, requests):
    process.stdin.write(requests)
    process.stdin.flush()


def receive(process):
    line = process.stdout.readline()
    if not line:
        raise RuntimeError(f"Unexpected end of runner output (status {process.poll()})")
    return json.loads(line)


def protocol(command, **fields):
    return json.dumps({"command": command, **fields}) + "\n"


def check(tool, load, raw):
    # Rumoca exposes the inboard section moment. The ground reaction has
    # the opposite sign. Rotation and transverse motion share global axes.
    displacement, rotation, moment = raw
    reaction = -moment if tool == "rumoca" else moment
    values = [displacement, rotation, reaction]
    expected = [load * 2**3 / (3 * EI), load * 2**2 / (2 * EI), -load * 2]
    for value, reference in zip(values, expected, strict=True):
        if not math.isclose(value, reference, rel_tol=0.005):
            raise ValueError(f"{tool}: got {values}, expected {expected} for {load} N")
    return values


def run_session(args, tool, elements, sample, directory):
    model = directory / "ACA01.mo"
    env = os.environ.copy()
    env.update({"OPENBLAS_NUM_THREADS": "1", "OMP_NUM_THREADS": "1",
                "RAYON_NUM_THREADS": "1", "JULIA_NUM_THREADS": "1",
                "JULIA_NUM_GC_THREADS": "1", "JULIA_PKG_PRECOMPILE_AUTO": "0",
                "JULIA_DEPOT_PATH": str(args.depot)})
    if tool == "rumoca":
        command = [str(args.rumoca), "sim", "--source-root", str(args.source_root),
                   str(model), "--model", "ACA01", "--t-end", "0.001", "--dt", "0.001",
                   "--cache-dir", str(args.cache), "--serve-stdio", "--input", "tipForce=0.1"]
    else:
        deck = args.openjfem / f"validation/cases/ACA01/cantilever_sol101_n{elements:02d}.bdf"
        command = [str(args.julia), "--startup-file=no", "--threads=1", "--gcthreads=1",
                   f"--project={args.openjfem}", str(Path(__file__).with_name("openjfem-runner.jl")),
                   str(deck), str(elements)]

    read_values = protocol("values", names=OUTPUTS)
    with (directory / f"{tool}-{sample}.log").open("w") as log:
        start = time.perf_counter_ns()
        with subprocess.Popen(["taskset", "-c", str(args.cpu), *command], cwd=directory,
                              env=env, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                              stderr=log, text=True) as process:
            if tool == "rumoca":
                hello = receive(process)
                if hello.get("event") != "hello" or hello["engine"]["engine"] != "cranelift":
                    raise RuntimeError(hello)
                send(process, read_values)
            first = receive(process)
            stop = time.perf_counter_ns()
            rows = [row(tool, elements, sample, "cold", 0, 0.1, first, stop - start)]
            if sample == 0 and args.requests:
                for i in range(args.warmups + args.requests):
                    # Distinct magnitudes, alternating signs. Every request
                    # must match the analytical result for its specific load.
                    load = (1 if i % 2 else -1) * (0.05 + (i + 1) * 0.001)
                    start = time.perf_counter_ns()
                    if tool == "rumoca":
                        send(process, protocol("set_input", name="tipForce", value=load) + read_values)
                        ack = receive(process)
                        if ack.get("event") != "ok":
                            raise RuntimeError(ack)
                    else:
                        send(process, f"{load}\n")
                    result = receive(process)
                    stop = time.perf_counter_ns()
                    phase = "warmup" if i < args.warmups else "warm"
                    rows.append(row(tool, elements, sample, phase, i, load, result, stop - start))
            send(process, protocol("close") if tool == "rumoca" else "close\n")
            if tool == "rumoca" and receive(process).get("event") != "closed":
                raise RuntimeError("Rumoca session failed to close")
            if process.wait(timeout=30):
                raise RuntimeError(f"{tool} exited with status {process.returncode}")
    return rows


def row(tool, elements, sample, phase, request, load, result, elapsed_ns):
    if tool == "rumoca" and result.get("event") != "values":
        raise RuntimeError(result)
    values = check(tool, load, result["values"])
    return dict(tool=tool, elements=elements, sample=sample, phase=phase, request=request,
                load=load, elapsed_ns=elapsed_ns, common_values=values, reply=result)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("rumoca", "source-root", "julia", "depot", "openjfem", "out", "cache"):
        parser.add_argument(f"--{name}", type=lambda value: Path(value).resolve(), required=True)
    default_model = Path(__file__).resolve().parents[4] / "examples/models/ACA01.mo"
    parser.add_argument("--model", type=lambda value: Path(value).resolve(), default=default_model)
    parser.add_argument("--cpu", type=int, required=True)
    parser.add_argument("--meshes", type=int, nargs="+", choices=(4, 8, 16, 32), default=[32, 4, 8, 16])
    parser.add_argument("--cold", type=int, default=5)
    parser.add_argument("--warmups", type=int, default=8)
    parser.add_argument("--requests", type=int, default=50)
    args = parser.parse_args()
    if args.cpu not in os.sched_getaffinity(0):
        parser.error("CPU is outside the allowed affinity mask")
    args.out.mkdir(parents=True, exist_ok=False)
    args.cache.mkdir(parents=True, exist_ok=True)
    source = args.model.read_text()
    element_binding = "elements(min=1)=32"
    if source.count(element_binding) != 1:
        parser.error(f"expected one {element_binding!r} in {args.model}")
    gc.disable()
    with (args.out / "samples.jsonl").open("w", buffering=1) as output:
        for elements in args.meshes:
            directory = args.out / f"n{elements}"
            directory.mkdir()
            (directory / "ACA01.mo").write_text(source.replace(element_binding,
                                                               f"elements(min=1)={elements}"))
            for sample in range(args.cold):
                tools = ("openjfem", "rumoca") if sample % 2 == 0 else ("rumoca", "openjfem")
                for tool in tools:
                    rows = run_session(args, tool, elements, sample, directory)
                    for entry in rows:
                        output.write(json.dumps(entry) + "\n")
                    print(f"{tool:8s} n={elements:2d} run={sample + 1}"
                          f" cold={rows[0]['elapsed_ns'] * 1e-9:.3f}s"
                          f" result={rows[0]['common_values']}", flush=True)


if __name__ == "__main__":
    main()
