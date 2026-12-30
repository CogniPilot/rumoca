"""Compare controlled rollouts and prepare the timing trace for session_replay."""
import argparse
import json
from pathlib import Path
import sys

import numpy as np

sys.path.insert(0, str(Path(__file__).resolve().parent.parent))
from hobie_surrogate.session import serve


DT = 0.04
INPUTS = ["throttle", "aileronCommand", "elevatorCommand", "rudderCommand"]
OUTPUTS = [
    f"{name}[{i+1}]"
    for name, width in (("state", 16), ("navigation", 10), ("force", 3), ("moment", 3))
    for i in range(width)
]


def maneuvers(seconds):
    t = np.arange(0, seconds, DT)
    zero = np.zeros_like(t)
    # Four inputs use separate frequency bands and phases.
    for name, throttle, bank, pitch, yaw in (
        ("cruise", .55+zero, zero, zero, zero),
        ("throttle", .5+.39*np.sin(.64*t), zero, zero, zero),
        ("roll", .49+zero, 5*np.sin(1.69*t), zero, .45*np.sin(1.69*t)),
        ("pitch", .55+zero, zero, 2.8*np.sin(1.43*t), zero),
        ("yaw", .55+zero, zero, zero, 3.8*np.sin(1.27*t)),
        ("mixed", .61+.31*np.sin(.7*t), 4.5*np.sin(1.7*t),
         2.5*np.sin(1.15*t+.3), 1.5*np.sin(2.2*t+.6)),
        ("steps", .45+.45*(t % 5 < 2),
         6.5*((t % 6 < 1)*1.0-(t % 6 >= 5)*1.0),
         3.0*((t % 4 < 1)*1.0-(t % 4 >= 3)*1.0), 2.1*(t % 6 < 1)),
    ):
        yield name, np.column_stack((throttle, np.deg2rad(bank),
                                     np.deg2rad(pitch-.7588), np.deg2rad(yaw)))


def rollout(session, controls):
    session("reset")
    values = []
    for commands in controls.tolist():
        session("set_inputs", inputs=list(zip(INPUTS, commands, strict=True)))
        session("step", dt=DT)
        sample = session("values", names=OUTPUTS)
        values.append(sample["values"])
    result = np.array(values, dtype=float)
    if not np.isfinite(result).all():
        raise ValueError("Incomplete or non-finite rollout")
    return result


def summarize(reference, predicted):
    def norm(array):
        return np.linalg.norm(array, axis=1)
    q, r = reference[:, 22:26], predicted[:, 22:26]
    # Resolve the quaternion sign first. atan2 remains accurate near zero error.
    r = np.where((q*r).sum(axis=1, keepdims=True) < 0, -r, r)
    angle = np.rad2deg(4*np.arctan2(norm(q-r), norm(q+r)))
    errors = predicted - reference
    quantities = {
        "speed_m_s": abs(errors[:, 0]),
        "incidence_deg": abs(np.rad2deg(errors[:, 1])),
        "sideslip_deg": abs(np.rad2deg(errors[:, 2])),
        "velocity_m_s": norm(errors[:, 19:22]),
        "attitude_deg": angle,
        "rates_deg_s": norm(np.rad2deg(errors[:, 6:9])),
        "position_m": norm(errors[:, 9:12]),
        "engine_percent": abs(errors[:, 12]),
        "actuators_deg": norm(np.rad2deg(errors[:, 13:16])),
        "force_N": norm(errors[:, 26:29]),
        "moment_Nm": norm(errors[:, 29:32]),
    }
    return {key: {"mean": float(e.mean()), "max": float(e.max()), "final": float(e[-1])}
            for key, e in quantities.items()}


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("compiler", type=Path)
    p.add_argument("reference", type=Path)
    p.add_argument("reduced", type=Path)
    p.add_argument("trace", type=Path)
    p.add_argument("--seconds", type=float, default=20.0)
    args = p.parse_args()
    if not np.isfinite(args.seconds) or args.seconds <= 0:
        p.error("duration must be finite and positive")
    results = {}
    cases = dict(maneuvers(args.seconds))
    args.trace.write_text(json.dumps(dict(dt=DT, inputs=INPUTS, outputs=OUTPUTS,
                                          rows=cases["mixed"].tolist())))
    with serve(args.compiler, args.reference) as teacher, serve(args.compiler, args.reduced) as player:
        for name, commands in cases.items():
            results[name] = summarize(rollout(teacher, commands), rollout(player, commands))
    print(json.dumps(results, indent=2))


if __name__ == "__main__":
    main()
