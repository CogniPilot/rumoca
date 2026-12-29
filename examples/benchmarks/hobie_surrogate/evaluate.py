"""Open-loop errors on complete, independently seeded passages.

Use recorded weather at the teacher's position. The separate live test steps the
placed scene, whose weather is sampled at the learner's own position instead.
"""

import argparse
import json
from pathlib import Path

import numpy as np
import torch

import cloth
from columns import STEP
from dynamics import N_FIELD, dataset, features
from export import read
from passages import columns, load, plant, series
from verify_export import decode, models


def geometry(table):
    return np.concatenate([cloth.points(table, k) for k in (0, 1)], -1)


def rotate(sail, points, trim):
    # Raked luffs from the detailed rig. Check the convention on teacher data.
    rake = (.112, np.arctan((2.26-.44+(5.85-.443)*np.tan(.112))/(5.85-.75)))[sail]
    axis = np.array([-np.sin(rake), 0, np.cos(rake)])
    sine, cosine = np.sin(trim)[..., None, None], np.cos(trim)[..., None, None]
    return (cloth.PIVOTS[sail] + points * cosine + np.cross(axis, points) * sine
            + ((points @ axis)[..., None] * axis) * (1-cosine))


def sail_metrics(y, x, reference):
    metrics = {}
    for sail, (name, region) in enumerate(zip(("main", "jib"), cloth.SAILS, strict=True)):
        shape = y[..., :192].reshape(*y.shape[:-1], 64, 3)[..., region, :]
        hull = rotate(sail, shape, x[..., 12+sail])
        truth = cloth.points(reference, sail).reshape(shape.shape)
        target = cloth.points(reference, sail, False).reshape(shape.shape)
        # Compare bend relative to the straight luff-to-leech chord at each
        # spanwise station. This isolates fullness from the angle of the sail.
        def bow(points):
            rows = points.reshape(-1, 4, 3)
            side = rows[:, 3] - rows[:, 0]
            side /= np.maximum(1e-8, np.linalg.norm(side, axis=-1, keepdims=True))
            d = rows[:, 1:3] - rows[:, :1]
            return np.linalg.norm(np.cross(side[:, None], d), axis=-1)

        metrics[name] = {
            "local": cloth.errors(shape, truth),
            "hull": cloth.errors(hull, target),
            "camber_mae_cm": float(100 * abs(bow(shape) - bow(truth)).mean()),
        }
    return metrics


def error(predicted, reference):
    d = predicted - reference
    distance = np.linalg.norm(d[..., :2], axis=-1)
    angle = lambda i: float(np.abs(np.degrees(np.arctan2(np.sin(d[..., i]),
                                                         np.cos(d[..., i])))).mean())
    return dict(n=len(d), mean_m=float(distance.mean()), p95_m=float(np.quantile(distance, .95)),
                course_deg=angle(2), speed_mps=float(abs(d[..., 3]).mean()),
                heel_deg=angle(10), pitch_deg=angle(11), main_deg=angle(12), jib_deg=angle(13))


def loads(y, reference):
    def compare(a, b):
        return dict(mae=float(abs(a-b).mean()), target_mae=float(abs(b).mean()))
    return {
        "pressure_pa": compare(y[..., 255:297], series(reference, "system.pressureJump", 42)),
        "main_n": compare(np.maximum(0, y[..., 333]), columns(reference, "mainLoad")[..., 0]),
        "jib_n": compare(np.maximum(0, y[..., 334:336]), columns(reference, "portJib starboardJib")),
        "foil_n": compare(y[..., 297:309], plant(reference, "bodyLoad", 4, 3).reshape(-1, 12)),
        "sail_n": compare(y[..., 309:315], plant(reference, "sailFluidForce", 2, 3).reshape(-1, 6)),
    }


def sample_readout(net, decoder, panel, x, weather):
    f = features(x, weather, net.scale, net.offset)
    y = decode(decoder(f), panel)
    if not torch.isfinite(y).all():
        raise ValueError("Invalid geometry or loads")
    return y.numpy()


def motion_trace(net, x, forcing, starts, steps):
    state = x[:, starts].flatten(0, 1)
    latent = state.new_zeros((len(state), net.memory))
    for i in range(steps):
        state, latent = net(state, forcing[:, starts+i].flatten(0, 1), latent)
        if not torch.isfinite(state).all():
            raise ValueError(f"Non-finite motion after {i+1} steps")
        yield i+1, state


def rollout(net, decoder, panel, data, x, forcing, end):
    starts = torch.arange(0, x.size(1)-end, round(1 / STEP))
    result = {}
    windows = columns(data.states, "contact")[..., 0]
    contact = np.zeros(x.size(0)*len(starts), dtype=bool)
    for step, estimate in motion_trace(net, x, forcing, starts, end):
        idx = starts+step
        contact |= windows[:, idx].flatten() >= 1
        if step not in (1, round(.1 / STEP), round(1 / STEP), round(5 / STEP), round(10 / STEP), round(30 / STEP), end):
            continue
        expected = x[:, idx].flatten(0, 1).numpy()
        actual = estimate.numpy()
        combined = error(actual, expected)
        combined["contact_windows"] = int(contact.sum())
        if contact.any() and not contact.all():
            combined["free"] = error(actual[~contact], expected[~contact])
        # Last frame has no next command, so use the last available field.
        weather = torch.cat((forcing[:, idx.clamp_max(forcing.size(1)-1), :N_FIELD],
                             forcing[:, idx-1, N_FIELD:]), -1).flatten(0, 1)
        output = sample_readout(net, decoder, panel, estimate, weather)
        ref = data.states[:, idx.numpy()].reshape(len(actual), -1)
        combined.update(sail_metrics(output, actual, ref))
        combined.update(loads(output, ref))
        result[round(step*STEP, 5)] = combined
    return result


@torch.no_grad()
def evaluate(motion, appearance, data):
    if not (motion["teacher"] == appearance["teacher"] == data.teacher):
        raise ValueError("Teacher mismatch")
    trained = set(motion["passages"] + appearance["passages"])
    if trained.intersection(data.ids):
        raise ValueError("Training leakage")
    net, decoder = models(motion, appearance)
    return benchmark(net, decoder, motion, appearance, data)


def benchmark(net, decoder, motion, appearance, data):
    """Use the same windows, passage launches and shape scores for each model."""
    x, forcing = map(torch.from_numpy, dataset(data))
    weather = torch.cat((forcing[:, 1:, :N_FIELD], forcing[:, :-1, N_FIELD:]), -1)
    conditional = sample_readout(net, decoder, appearance, x[:, 1:-1], weather)
    reference = data.states[:, 1:-1].reshape(-1, data.states.shape[-1])
    prediction = conditional.reshape(-1, conditional.shape[-1])
    return dict(
        teacher=data.teacher, train_motion=len(motion["passages"]),
        train_appearance=len(appearance["passages"]), seeds=data.ids,
        conditioned={**sail_metrics(prediction, x[:, 1:-1].reshape(-1, 31).numpy(), reference),
                     **loads(prediction, reference)},
        windows=rollout(net, decoder, appearance, data, x, forcing, round(5 / STEP)),
        launch=rollout(net, decoder, appearance, data, x, forcing, forcing.size(1)),
    )


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("motion", type=Path)
    parser.add_argument("panel", type=Path)
    parser.add_argument("data", type=Path, nargs="+")
    parser.add_argument("--split", default="validation", choices=("validation", "test"))
    parser.add_argument("--ids", type=int, nargs="+")
    args = parser.parse_args()
    torch.set_num_threads(1)
    evaluation = evaluate(read(args.motion), read(args.panel), load(args.data, args.split, ids=args.ids))
    print(json.dumps(evaluation, allow_nan=False, indent=2))
