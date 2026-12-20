"""Read rollout metadata and format the benchmark's shared counters."""

import json
import time


def read_layout(rollout):
    layout = json.loads((rollout / "layout.json").read_text())
    manifest = rollout.parent.parent / "manifest.json"
    if "environments" not in layout and manifest.is_file():
        layout["environments"] = json.loads(manifest.read_text())["environments"]
    return layout


def backend_name(layout):
    backend = layout.get("backend", "mujoco-warp")
    return {"mujoco-warp": "MuJoCo Warp", "rumoca": "Rumoca"}.get(backend, backend)


def view_title(layout):
    return f"{layout.get('activity', 'MicroDuck')} ({backend_name(layout)})"


def counters(layout, entry):
    elapsed = entry["training_elapsed_seconds"]
    steps = entry.get("total_steps")
    if steps is None and "environments" in layout:
        steps = layout["environments"] * entry["frames"] * (entry["iteration"] + 1)
    rate = steps / elapsed if steps is not None and elapsed > 0 else None
    return time.strftime("%H:%M:%S", time.gmtime(elapsed)), rate
