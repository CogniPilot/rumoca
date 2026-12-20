"""Build the same-process CPU comparison for the pinned free-flight rig."""

import argparse
import csv
import json
import os
from pathlib import Path
from statistics import median
import subprocess
from xml.etree import ElementTree

import mujoco


def references(fmu, trajectory):
    description = ElementTree.parse(fmu / "modelDescription.xml").getroot()
    variables = {var.get("name"): int(var.get("valueReference")) for var in description.findall("./ModelVariables/*")}
    token = json.dumps(description.attrib["instantiationToken"])
    lines = [f"static const char model_token[] = {token};"]
    lines.extend(f"static const fmi3ValueReference vr_{name} = {variables[name]};"
                 for name in ("q", "v", "effort", "qNext", "vNext"))
    for name, key in (("start_q", "q_start"), ("start_v", "v_start"), ("applied_effort", "effort")):
        values = ", ".join(map(repr, trajectory[key]))
        lines.append(f"static const double {name}[] = {{{values}}};")
    return "\n".join(lines) + "\n"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("fmu", type=Path, help="unpacked source FMU directory")
    parser.add_argument("scene", type=Path)
    parser.add_argument("reference", type=Path, help="mujoco.json from prepare_walk_probe.py")
    parser.add_argument("output", type=Path)
    parser.add_argument("--cc", default=os.environ.get("CC", "cc"))
    parser.add_argument("--dynamics-only", action="store_true", help="also disable reference sensors")
    args = parser.parse_args()

    script = Path(__file__).resolve()
    repo = script.parents[3]
    headers = repo / "crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers"
    mujoco_dir = Path(mujoco.__file__).resolve().parent
    library = mujoco_dir / f"libmujoco.so.{mujoco.__version__}"
    sources = args.fmu / "sources"
    trajectory = json.loads(args.reference.read_text())
    args.output.mkdir(parents=True, exist_ok=True)
    (args.output / "flight-references.h").write_text(references(args.fmu, trajectory))
    executable = args.output / "flight-pair"
    command = [args.cc, "-O3", "-std=c11", "-march=native", "-ffp-contract=fast",
               "-I", str(args.output), "-I", str(headers), "-I", str(sources),
               "-I", str(mujoco_dir / "include"), str(script.with_name("flight_pair.c")),
               *map(str, sorted(sources.glob("*.c"))), str(library),
               f"-Wl,-rpath,{mujoco_dir}", "-lm", "-lpthread", "-o", str(executable)]
    subprocess.run(command, check=True)
    run = [executable.resolve(), args.scene.resolve()]
    if args.dynamics_only:
        run.append("--dynamics-only")
    process = subprocess.run(run, check=True, capture_output=True, text=True)
    print(process.stderr, end="")
    rows = list(csv.DictReader(process.stdout.splitlines()))
    result = {"dynamics": trajectory["dynamics"], "mujoco_version": mujoco.__version__,
              "reference_sensors": not args.dynamics_only,
              "samples": rows, "median_us": {name: median(float(row[name]) for row in rows) for name in rows[0]}}
    (args.output / "timing.json").write_text(json.dumps(result, indent=2) + "\n")
    print(json.dumps(result["median_us"]))


if __name__ == "__main__":
    main()
