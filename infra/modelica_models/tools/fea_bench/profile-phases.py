# SPDX-License-Identifier: Apache-2.0
"""Timestamp compiler logs and first benchmark response on a common clock."""
from pathlib import Path
import json
import os
import subprocess
import sys
import threading
import time

from compare import OUTPUTS, check, protocol, receive, send

rumoca, library, cache, model, julia, checkout, depot, output = (Path(arg).resolve() for arg in sys.argv[1:])
files = [library / path for path in ("package.mo", "FEA/package.mo", "FEA/cantilever.mo",
                                     "LinearAlgebra/package.mo", "LinearAlgebra/solveBandedSPD.mo")]
output.mkdir(exist_ok=False)
env = {**os.environ, "JULIA_DEPOT_PATH": str(depot), "JULIA_NUM_THREADS": "1",
       "JULIA_NUM_GC_THREADS": "1", "OPENBLAS_NUM_THREADS": "1", "OMP_NUM_THREADS": "1",
       "RAYON_NUM_THREADS": "1", "JULIA_PKG_PRECOMPILE_AUTO": "0"}
base = [str(rumoca), "sim", str(model), "--model", "ACA01", "--t-end", "0.001", "--dt", "0.001",
        "--cache-dir", str(cache), "--serve-stdio", "--input", "tipForce=0.1", "--verbose"]
commands = {
    "rumoca-full": [*base, "--source-root", str(library)],
    "rumoca-focused": [*base, *(part for path in files for part in ("--source-root", str(path)))],
    "openjfem": [str(julia), "--startup-file=no", "--threads=1", "--gcthreads=1",
                  f"--project={checkout}", str(Path(__file__).with_name("profile-openjfem.jl")),
                  str(checkout / "validation/cases/ACA01/cantilever_sol101_n32.bdf")],
}


def timed_start(label, command, run):
    started = time.perf_counter_ns()

    def elapsed():
        return (time.perf_counter_ns() - started) / 1e9

    def timestamp_stderr(stream):
        with (output / f"{label}-{run}.log").open("w") as log:
            for line in stream:
                log.write(f"{elapsed():.9f} {line}")

    with subprocess.Popen(["taskset", "-c", "2", *command], stdin=subprocess.PIPE,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE, env=env,
                          text=True) as process:
        reader = threading.Thread(target=timestamp_stderr, args=(process.stderr,))
        reader.start()
        handshake = None
        if label.startswith("rumoca"):
            greeting = receive(process)
            assert greeting["engine"]["engine"] == "cranelift"
            handshake = elapsed()
            send(process, protocol("values", names=OUTPUTS))
        response = receive(process)
        first_values_at = elapsed()
        values = check(label.split("-")[0], 0.1, response["values"])
        if handshake is not None:
            send(process, protocol("close"))
            assert receive(process)["event"] == "closed"
        assert process.wait(timeout=30) == 0
        reader.join()
    return dict(label=label, run=run, handshake=handshake, result=first_values_at,
                values=values, stages=response.get("stages"))


with (output / "samples.jsonl").open("w", buffering=1) as results:
    for run in range(3):
        labels = list(commands)
        if run % 2:
            labels.reverse()
        for label in labels:
            result = timed_start(label, commands[label], run)
            results.write(json.dumps(result) + "\n")
            print(result, flush=True)
