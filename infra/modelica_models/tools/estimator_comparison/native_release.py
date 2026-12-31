"""Adapt the external replay boundary to the pinned stable firmware APIs."""

import hashlib
import json
from pathlib import Path

_PINS = Path(__file__).resolve().parents[4] / "examples/benchmarks/estimation/revisions.json"
SOURCE_PINS = {name: entry["rev"] for name, entry in json.loads(_PINS.read_text()).items()}


def digest(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def hashes(root, paths):
    return {str(p.relative_to(root)): digest(p) for p in sorted(paths) if p.is_file()}


def px4_release_adapter(text, release, replace):
    if release != "v1.17.0":
        raise ValueError("Unsupported PX4 replay API")
    replacements = (
        (
            "\tFusionControl *fc = ekf.getFusionControlHandle();\n"
            "\tfc->mag.enabled = !mag.empty(); fc->baro.enabled = !baro.empty();\n"
            "\tfc->gps.enabled = use_gps; fc->of.enabled = use_flow; fc->rng.enabled = use_flow;\n",
            "",
        ),
        ("\tekf.set_armed_status(false);\n", ""),
        ("\t\tekf.set_armed_status(in_air);\n", ""),
        (" armed=%d", ""),
        (" (int)f.armed,", ""),
    )
    for before, after in replacements:
        text = replace(text, before, after)
    return text
