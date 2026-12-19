# SPDX-License-Identifier: Apache-2.0
"""Time the vortex-lattice wing ladder in Rumoca and Zephyr on one pinned Linux CPU.

Zephyr runs its own solver-comparison adapter from the checkout made by
prepare-zephyr.sh. Rumoca runs VLMWing.mo, which calls the library's
Rumoca.CFD.VortexLattice.solve, either as generated C (c-ode) or in a warm
`rumoca sim --serve-stdio` session. Each tool writes one JSON record per
lattice to OUT/<tool>.json.
"""

import argparse
import json
import os
from pathlib import Path
import resource
import statistics
import subprocess
import time

HERE = Path(__file__).resolve().parent
LATTICES = [(4, 8), (4, 16), (8, 16), (8, 32), (8, 64), (16, 64), (16, 128), (16, 256)]
# The solver-comparison timing protocol: one untimed warm-up, then at least three
# samples, more until two seconds have passed, at most fifteen. A warm-up over
# twenty seconds leaves one sample. A first sample over 120 s ends the ladder.
WARMUPS, MIN_REPEATS, MAX_REPEATS, TARGET_S, SINGLE_S, STOP_S = 1, 3, 15, 2.0, 20.0, 120.0
ALPHA_DEG = 5.0
ONE_THREAD = {name: "1" for name in (
    "RAYON_NUM_THREADS", "OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS")}


def pinned(cpu):
    return ["taskset", "-c", str(cpu)]


def environment():
    return {**os.environ, **ONE_THREAD}


def unlimited_stack():
    # Generated C keeps the n x n influence matrix in automatic storage.
    resource.setrlimit(resource.RLIMIT_STACK, (resource.RLIM_INFINITY, resource.RLIM_INFINITY))


def record(tool, nc, ns, times=None, error=None, **values):
    row = {"tool": tool, "nc": nc, "ns": ns, "panels": 2 * nc * ns}
    if times:
        row |= {"times": times, "median_s": statistics.median(times)}
    if error:
        row["error"] = error
    return row | values


def run_zephyr(args, nc, ns):
    out = subprocess.run(pinned(args.cpu) + [str(args.zephyr), str(nc), str(ns), "function"],
                         env=environment(), capture_output=True, text=True, check=True,
                         timeout=args.timeout)
    data = json.loads(out.stdout)
    return record("zephyr", nc, ns, times=data["times"], CL=data["CL"], CDi=data["CDi"])


def case_source(nc, ns):
    name = f"V{nc}_{ns}"
    text = (HERE / "VLMWing.mo").read_text()
    return name, f"{text}\nmodel {name} = VLMWing(nc={nc}, ns={ns});\n"


def write_case(args, nc, ns):
    name, text = case_source(nc, ns)
    directory = args.work / name
    directory.mkdir(parents=True, exist_ok=True)
    source = directory / f"{name}.mo"
    source.write_text(text)
    return name, directory, source


def run_rumoca_c(args, nc, ns):
    name, directory, source = write_case(args, nc, ns)
    generated = directory / "c-ode"
    started = time.perf_counter()
    subprocess.run([str(args.rumoca), "compile", str(source), "--model", name,
                    "--source-root", str(args.source_root), "--target", "c-ode",
                    "--output", str(generated)], check=True, capture_output=True, text=True,
                   timeout=args.timeout)
    compile_s = time.perf_counter() - started
    probe = directory / "probe"
    subprocess.run([args.cc, "-O3", f"-DMODEL={name}",
                    f'-DMODEL_HEADER="{generated / (name + "_ode.h")}"',
                    str(HERE / "c_probe.c"), str(generated / f"{name}_ode.c"), "-lm",
                    "-o", str(probe)], check=True, capture_output=True, text=True)
    out = subprocess.run(pinned(args.cpu) + [str(probe)] + [str(value) for value in (
        WARMUPS, MIN_REPEATS, MAX_REPEATS, TARGET_S, SINGLE_S)], env=environment(),
        capture_output=True, text=True, check=True, timeout=args.timeout,
        preexec_fn=unlimited_stack)
    data = json.loads(out.stdout)
    return record("rumoca-c", nc, ns, times=data["times"], CL=data["CL"], CDi=data["CDi"],
                  compile_s=compile_s)


def run_rumoca_session(args, nc, ns):
    name, directory, source = write_case(args, nc, ns)
    command = pinned(args.cpu) + [
        str(args.rumoca), "sim", str(source), "--model", name, "--source-root",
        str(args.source_root), "--t-end", "0.001", "--dt", "0.001", "--serve-stdio",
        "--input", f"alphaDeg={ALPHA_DEG}"]
    started = time.perf_counter()
    process = subprocess.Popen(command, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                               stderr=subprocess.DEVNULL, text=True, env=environment())

    def call(command, **fields):
        process.stdin.write(json.dumps({"command": command, **fields}) + "\n")
        process.stdin.flush()
        line = process.stdout.readline()
        if not line:
            raise RuntimeError(f"rumoca session ended (status {process.poll()})")
        return json.loads(line)

    def evaluate(alpha):
        if call("set_input", name="alphaDeg", value=alpha).get("event") != "ok":
            raise RuntimeError("set_input refused")
        # Values come back in the order they were named.
        cl, cdi = call("values", names=["CL", "CDi"])["values"]
        return {"CL": cl, "CDi": cdi}

    try:
        process.stdout.readline()  # hello
        call("values", names=["CL", "CDi"])
        first_s = time.perf_counter() - started
        times, calls, start, limit = [], 0, None, MAX_REPEATS
        while True:
            # Change alpha each request so the session cannot reuse the previous result.
            alpha = ALPHA_DEG + 1e-9 * (calls % 2 + 1)
            begun = time.perf_counter()
            evaluate(alpha)
            elapsed = time.perf_counter() - begun
            calls += 1
            if calls <= WARMUPS:
                limit = 1 if elapsed > SINGLE_S else MAX_REPEATS
                start = time.perf_counter()
                continue
            times.append(elapsed)
            if len(times) >= limit or (
                    len(times) >= MIN_REPEATS and time.perf_counter() - start >= TARGET_S):
                break
        values = evaluate(ALPHA_DEG)
        call("close")
    finally:
        process.kill()
        process.wait()
    return record("rumoca-session", nc, ns, times=times, CL=values["CL"], CDi=values["CDi"],
                  first_result_s=first_s)


RUNNERS = {"zephyr": run_zephyr, "rumoca-c": run_rumoca_c, "rumoca-session": run_rumoca_session}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--tools", nargs="+", choices=RUNNERS, default=["zephyr", "rumoca-c"])
    parser.add_argument("--rumoca", type=lambda value: Path(value).resolve())
    parser.add_argument("--source-root", type=lambda value: Path(value).resolve(),
                        default=HERE.parents[3] / "modelica" / "Rumoca")
    parser.add_argument("--zephyr", type=lambda value: Path(value).resolve(),
                        help="zephyr-solver-comparison built by prepare-zephyr.sh")
    parser.add_argument("--cc", default="cc")
    parser.add_argument("--cpu", type=int, required=True)
    parser.add_argument("--lattices", nargs="+", default=None,
                        help="NCxNS pairs, e.g. 4x8 8x32; default is the full ladder")
    parser.add_argument("--work", type=lambda value: Path(value).resolve(), required=True)
    parser.add_argument("--out", type=lambda value: Path(value).resolve(), required=True)
    parser.add_argument("--timeout", type=float, default=3600)
    args = parser.parse_args()
    if any(tool.startswith("rumoca") for tool in args.tools) and not args.rumoca:
        parser.error("--rumoca is required for Rumoca tools")
    if "zephyr" in args.tools and not args.zephyr:
        parser.error("--zephyr is required for the zephyr tool")
    lattices = LATTICES if args.lattices is None else [
        tuple(int(part) for part in pair.split("x")) for pair in args.lattices]
    args.out.mkdir(parents=True, exist_ok=True)
    for tool in args.tools:
        rows = []
        for nc, ns in lattices:
            try:
                row = RUNNERS[tool](args, nc, ns)
            except (subprocess.SubprocessError, RuntimeError, OSError, ValueError) as error:
                rows.append(record(tool, nc, ns, error=str(error)[:300]))
                break
            rows.append(row)
            print(f"{tool} {2 * nc * ns} panels: {row['median_s'] * 1e3:.3f} ms "
                  f"CL {row['CL']:.6f} CDi {row['CDi']:.7f}", flush=True)
            if row["times"][0] > STOP_S:
                break
        (args.out / f"{tool}.json").write_text(json.dumps({
            "tool": tool, "cpu": args.cpu, "loadavg": os.getloadavg(), "records": rows},
            indent=1) + "\n")


if __name__ == "__main__":
    main()
