"""Matched control pulses for placed sessions, independent of training data.

Each group starts at Harbor launch. From the same warm-up in the same sea,
compare an unperturbed run to a single held or pulsed command. This measures
the maneuver that the command caused separately from the underlying motion.
"""

import argparse
from hashlib import sha256
from pathlib import Path
import time

import numpy as np

from collect import replay
from columns import COMMANDS, STEP
from live import common_outputs
from session import serve

START = 10.0
DURATION = 17.0
# Crosswind on both tacks and two oblique headings. Sea state is held fixed
# within each trial (wave height still varies with position and time).
CONDITIONS = ((5.1, 0., 0.), (-5.1, 0., 0.), (6., -3., .42), (-4.8, 2., .62))
PULSES = {
    "steady": None,
    "helm_negative": ("helm", -.48, 3.),
    "helm_positive": ("helm", .48, 3.),
    "ease": ("winch", .8, 1.),
    "haul": ("winch", -.4, .8),
    "traveler": ("traveler", .92, 7.),
    "jib": ("jib", .15, 7.),
    "move": ("outboard", .55, 4.),
}


def commands(condition, trial, method):
    east, north, sea = CONDITIONS[condition]
    initial = dict(sceneWindEast=east, sceneWindNorth=north, sceneSeaState=sea, helm=0,
                   winch=0, autopilot=0, vang=.5, downhaul=.5, outhaul=.65,
                   sailVortexLattice=method, deckManual=1, jibManual=1, tackAssist=1,
                   crewManual=1, traveler=.2, lead=.45, jib=.55*np.sign(east),
                   halyard=.55, foreAft=0, outboard=0, showCrew=1)
    u = np.tile([initial[k] for k in COMMANDS], (round(DURATION/STEP), 1))
    if pulse := PULSES[trial]:
        key, value, duration = pulse
        if key in ("jib", "outboard"):
            value *= np.sign(east)
        n, count = round(START / STEP), round(duration / STEP)
        u[n:n+count, COMMANDS.index(key)] = value
    return u


def collect(args):
    names = common_outputs()
    digest = sha256(args.session.read_bytes()).hexdigest()
    args.folder.mkdir(parents=True, exist_ok=True)
    with serve(args.compiler, args.session) as request:
        count = 0
        for i in args.case:
            for trial in PULSES:
                path = args.folder / f"{i}-{trial}.npz"
                inputs = commands(i, trial, args.method)
                if path.exists():
                    with np.load(path, allow_pickle=False) as saved:
                        if str(saved["digest"]) != digest or not np.array_equal(saved["inputs"], inputs):
                            raise ValueError(f"Different trial in {path}")
                    continue
                if count:
                    request("reset")
                t = time.monotonic()
                states = replay(request, inputs, names)
                elapsed = time.monotonic() - t
                count += 1
                temp = path.with_suffix(".tmp.npz")
                np.savez_compressed(temp, names=names, inputs=inputs, states=states, dt=STEP,
                                    digest=digest, start=START, elapsed=elapsed)
                temp.replace(path)
                print(i, trial, f"{elapsed:.2f}s", flush=True)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("session", type=Path)
    parser.add_argument("folder", type=Path)
    parser.add_argument("--method", type=int, default=0, choices=(0, 1, 2))
    parser.add_argument("--case", type=int, nargs="+", default=range(len(CONDITIONS)))
    collect(parser.parse_args())
