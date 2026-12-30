"""Measure paired helm, rig and crew response in an independently simulated sea.

Each curve is the change from the matching steady run. A model that ignores the
input has a relative RMS error of one. The fitted gain and residual include both
onset and recovery. Also report absolute errors on the original trajectories.
"""

import argparse
import json
from pathlib import Path

import numpy as np

from columns import STEP
from live import common_outputs
from steps import CONDITIONS, PULSES, START, commands

NAMES = common_outputs()
BEGIN = round(START / STEP)


def read(folder, case, trial, method):
    path = folder / f"{case}-{trial}.npz"
    with np.load(path, allow_pickle=False) as f:
        if (f["dt"] != STEP or f["start"] != START or list(f["names"]) != NAMES
                or not np.array_equal(f["inputs"], commands(case, trial, method))):
            raise ValueError(f"Unexpected step inputs in {path}")
        if not np.isfinite(f["states"]).all():
            raise ValueError(f"Non-finite response in {path}")
        return str(f["digest"]), f["states"]


def signals(y):
    def field(name):
        return y[:, NAMES.index(name)]

    def degrees(name):
        return np.rad2deg(np.unwrap(field(name)))

    start = NAMES.index("system.plant.rigContactVertices[1,1]")
    sails = y[:, start:start + 3*64].reshape(len(y), 64, 3)
    p = NAMES.index("system.pressureJump[1]")
    return dict(
        surge_mps=field("system.plant.surge"), sway_mps=field("system.plant.sway"),
        yaw_deg_s=np.rad2deg(field("system.plant.yawRate")),
        heel_deg=degrees("heel"), pitch_deg=degrees("system.plant.pitch"),
        roll_deg_s=np.rad2deg(field("system.plant.rollRate")),
        rudder_deg=degrees("rudder"), main_deg=degrees("mainTrim"), jib_deg=degrees("jibTrim"),
        main_sheet_m=field("payout"), crew_m=field("crewY"), car=field("actualMainCar"),
        main_N=field("mainLoad"), jib_N=field("portJib")+field("starboardJib"),
        main_xyz_cm=100*sails[:, :40], jib_xyz_cm=100*sails[:, 40:],
        main_camber_cm=camber(sails[:, :40]), jib_camber_cm=camber(sails[:, 40:]),
        pressure_Pa=y[:, p:p+42],
    )


def camber(sail):
    rows = sail.reshape(len(sail), -1, 4, 3)
    chord = rows[:, :, 3] - rows[:, :, 0]
    direction = chord / np.maximum(np.linalg.norm(chord, axis=-1, keepdims=True), 1e-7)
    bow = np.cross(direction[:, :, None], rows[:, :, 1:3] - rows[:, :, :1])
    return 100 * np.linalg.norm(bow, axis=-1)


def score(reference, estimate):
    """Gain of 1 means the best scalar projection onto the target is unity."""
    target = np.mean(reference ** 2)
    d = abs(estimate - reference)
    result = dict(mae=float(d.mean()), p95=float(np.quantile(d, .95)),
                  target_rms=float(np.sqrt(target)))
    if target > 1e-12:
        result["gain"] = float(np.mean(estimate * reference) / target)
        result["relative_rms"] = float(np.sqrt(np.mean(d ** 2) / target))
    return result


def response_metrics(reference, estimate):
    group = {}
    for k in reference[0]:
        actual = np.stack([s[k] for s in estimate])
        expected = np.stack([s[k] for s in reference])
        group[k] = score(expected, actual)
    return group


def curves(root, cases, method):
    result, digests = {}, set()
    for case in cases:
        for trial in PULSES:
            digest, state = read(root, case, trial, method)
            digests.add(digest)
            if trial == "steady":
                steady = state
            # Complete snapshots include the control sent for the previous
            # interval. Equality up to the first command verifies a clean reset.
            np.testing.assert_allclose(state[:BEGIN+1], steady[:BEGIN+1], atol=1e-7, rtol=1e-7)
            result[case, trial] = signals(state[BEGIN+1:])
            if state[:, NAMES.index("contact")].max() >= 1:
                raise ValueError(f"Contact in {root}/{case}-{trial}")
    if len(digests) != 1:
        raise ValueError("Mixed sessions")
    return digests.pop(), result


def changes(table, cases, trial):
    def difference(a, b):
        return {k: a[k] - b[k] for k in a}
    return [difference(table[c, trial], table[c, "steady"]) for c in cases]


def assess(reference, estimate, cases, method):
    teacher, truth = curves(reference, cases, method)
    learner, predicted = curves(estimate, cases, method)
    paired = {}
    for trial, command in PULSES.items():
        if command is not None:
            paired[trial] = response_metrics(changes(truth, cases, trial),
                                            changes(predicted, cases, trial))
    absolute = response_metrics(list(truth.values()), list(predicted.values()))
    return dict(teacher=teacher, learner=learner, cases=list(cases), method=method,
                absolute=absolute, response=paired)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("reference", type=Path)
    parser.add_argument("estimate", type=Path)
    parser.add_argument("--method", type=int, default=0, choices=(0, 1, 2))
    parser.add_argument("--case", type=int, nargs="+", default=range(len(CONDITIONS)))
    args = parser.parse_args()
    print(json.dumps(assess(args.reference, args.estimate, args.case, args.method),
                     allow_nan=False, indent=2))
