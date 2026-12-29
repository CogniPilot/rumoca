"""Replay only pilot and weather commands against the placed neural Hobie.

The learner must generate its own water observations, motion, sail angles and
deformation. Read every helm display plus both meshes, pressure and rig loads.
"""

import argparse
import json
from pathlib import Path
import time

import numpy as np

from columns import OBSERVED, PANEL, expand
from collect import replay
from passages import load, select
from session import serve


def common_outputs():
    plant = ["east", "north", "heading", "surge", "sway", "vertical", "yawRate", "pitch",
             "rollRate", "pitchRate", "heave", "trimRate:2", "mainClewOffset", "boomElevation",
             "mastRotation", "jibSheet", "linePaid:3", "rigContactVertices:64:3",
             "mastStations:8:3", "standingPaths:4:3:3", "sheetYaw:3", "sectionVolume:2:6"]
    system = ["pressureJump:42", "strength:9", "windSpeed:2", "waterSpeed:2"]
    return [*PANEL, *expand(plant, "system.plant."), *expand(system, "system.")]


def summary(states, reference, names):
    def values(keys):
        return states[:, select(names, keys)] - reference[:, select(OBSERVED, keys)]
    def angle(name):
        a = values(name)
        return abs(np.arctan2(np.sin(a), np.cos(a))).mean() * 180 / np.pi
    d = np.linalg.norm(values("system.plant.east system.plant.north"), axis=-1)
    vertices = values(" ".join(expand(["rigContactVertices:64:3"], "system.plant.")))
    dist = np.linalg.norm(vertices.reshape(len(d), 64, 3), axis=2)
    panel = values(" ".join(PANEL))
    panel[:, PANEL.index("course")] = (panel[:, PANEL.index("course")] + 180) % 360 - 180
    panel[:, PANEL.index("angle")] = (panel[:, PANEL.index("angle")] + np.pi) % (2*np.pi) - np.pi
    return dict(endpoint_m=d[-1], path_mean_m=d.mean(), peak_m=d.max(), course_deg=angle("system.plant.heading"),
                main_deg=angle("mainTrim"), jib_deg=angle("jibTrim"),
                main_cm=100*np.sqrt((dist[:, :40]**2).mean()),
                jib_cm=100*np.sqrt((dist[:, 40:]**2).mean()),
                peak_contact=float(states[:, names.index("contact")].max()),
                panel_mae=dict(zip(PANEL, np.abs(panel).mean(0).tolist(), strict=True)))


def run(args):
    data = load(args.data, args.split, ids=args.ids)
    names = common_outputs()
    start = time.perf_counter()
    with serve(args.compiler, args.session) as request:
        print(json.dumps(dict(startup=time.perf_counter()-start, teacher=data.teacher,
                              names=len(names))), flush=True)
        for k, seed in enumerate(data.ids):
            if k:
                request("reset")
            start = time.perf_counter()
            states = replay(request, data.commands[k], names)
            elapsed = time.perf_counter()-start
            metrics = summary(states, data.states[k], names)
            print(json.dumps(dict(seed=seed, elapsed=elapsed, **metrics), allow_nan=False), flush=True)
            if args.out:
                args.out.mkdir(exist_ok=True, parents=True)
                np.savez_compressed(args.out / f"{seed:06d}.npz", names=names, states=states,
                                    inputs=data.commands[k], teacher=data.teacher)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("session", type=Path)
    parser.add_argument("data", nargs="+", type=Path)
    parser.add_argument("--split", choices=("test", "validation"), default="validation")
    parser.add_argument("--out", type=Path)
    parser.add_argument("--ids", type=int, nargs="+")
    run(parser.parse_args())
