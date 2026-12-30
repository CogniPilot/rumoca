"""Fit a recurrent sampled flow map using truncated, free-running trajectories."""

import argparse
import json
from pathlib import Path
from time import perf_counter

import numpy as np
import torch

from columns import STEP
from dynamics import Dynamics, POSITION, STATE, FIELD, CONTROL, N_FIELD, dataset
from passages import load, columns


def batches(data, device):
    x, forcing = dataset(data)
    contact = columns(data.states, "contact")[..., 0]
    return [torch.as_tensor(a, device=device) for a in (x, forcing, contact)]


def mirrored(batch):
    """Reflect the local experiment across east. Swap physical port/starboard lines."""
    x, forcing, contact = batch
    y, f = x.clone(), forcing.clone()
    for field in ("north", "heading", "sway", "yawRate", "rollRate", "heel",
                  "mainTrim", "jibTrim", "trimRate[1]", "trimRate[2]", "mastRotation",
                  "mainCar", "travelerVelocity", "crewY", "rudder"):
        y[..., (POSITION + STATE).index(field)] *= -1
    port = (POSITION + STATE).index("linePaid[2]")
    y[..., port:port + 2] = x[..., port:port + 2].flip(-1)
    for field in ("windNorth", "currentNorth", "orbitalNorth"):
        f[..., FIELD.index(field)] *= -1
    f[..., N_FIELD - 1] *= -1
    for field in ("helm", "jib", "outboard"):
        f[..., N_FIELD + CONTROL.index(field)] *= -1
    return torch.cat((x, y)), torch.cat((forcing, f)), torch.cat((contact, contact))


def errors():
    # Typical single-step changes. Weight the six velocities most strongly.
    return torch.tensor([
        .035, .08, .035, .15, .055, .055, .035, .02, .02,
        .07, .13, .65, 1.9, .18, .10, .08, .92, .21, .18, .36, .36,
        .09, .06, .05, .10, .07, .05, .025,
    ])


def loss(net, data, horizon, size):
    x, forcing, contact = data
    device = x.device
    trajectory = torch.randint(len(x), (size,), device=device)
    t = torch.randint(forcing.size(1) - horizon + 1, (size,), device=device)
    # Include transitions from launch, acceleration and rig settling.
    t = torch.where(torch.rand(size, device=device) < .06, 0, t)
    xp = x[trajectory, t]
    noise = torch.randn_like(xp[:, 3:]) * net.scale[:len(STATE)] * .0018
    xp = torch.cat((xp[:, :3], xp[:, 3:] + noise), -1)
    h = xp.new_zeros((size, net.memory))
    scale = net.increment_scale
    total = xp.new_zeros(())
    valid = xp.new_ones((size,))
    for i in range(horizon):
        xp, h = net(xp, forcing[trajectory, t+i], h)
        err = xp[:, 3:] - x[trajectory, t+i+1, 3:]
        dist = err / (scale * ((i + 1) ** .55))
        valid = valid * (contact[trajectory, t+i+1] < 1)
        point = (torch.sqrt(1 + dist.square()) - 1).mean(-1)
        # Short-time velocity bias accumulates into heading and position drift.
        # Wrap angles at the seam. Penalize accumulated error without letting a
        # single divergent roll-out dominate the gradient.
        delta = xp[..., :3] - x[trajectory, t+i+1, :3]
        course = (delta[..., 2] / 2).sin() * 2
        seconds = STEP * (i+1)
        drift = (course / (.013 + .018 * seconds)).square()
        drift = drift + (delta[..., :2] / (.05 + .13 * seconds)).square().sum(-1)
        total = total + ((point + .070 * ((1 + drift).sqrt() - 1)) * valid).mean()
    return total / horizon


def optimizer_step(model, optimizer, objective):
    optimizer.zero_grad(set_to_none=True)
    value = objective()
    value.backward()
    torch.nn.utils.clip_grad_norm_(model.parameters(), 1)
    optimizer.step()
    return value.detach()


def updater(model, objective, rate, use_graph):
    # CUDA graphs amortize launching the small tensor operations during training.
    # The exported model has no dependency on CUDA or the training software.
    optimizer = torch.optim.AdamW(model.parameters(), lr=rate, fused=use_graph,
                                  capturable=use_graph, weight_decay=.001)
    if not use_graph:
        return lambda: optimizer_step(model, optimizer, objective)
    stream = torch.cuda.Stream()
    stream.wait_stream(torch.cuda.current_stream())
    with torch.cuda.stream(stream):
        for _ in range(3):
            optimizer_step(model, optimizer, objective)
    torch.cuda.current_stream().wait_stream(stream)
    graph = torch.cuda.CUDAGraph()
    with torch.cuda.graph(graph):
        value = optimizer_step(model, optimizer, objective)

    def replay():
        graph.replay()
        return value

    return replay


@torch.no_grad()
def metrics(net, data, horizon=round(5 / STEP)):
    x, forcing, contact = data
    start = torch.arange(0, x.shape[1] - horizon, round(1 / STEP), device=x.device)
    xp = x[:, start].flatten(0, 1)
    h = xp.new_zeros((len(xp), net.memory))
    keep = torch.ones(len(xp), device=x.device, dtype=bool)
    out = {}
    for i in range(horizon):
        xp, h = net(xp, forcing[:, start+i].flatten(0, 1), h)
        keep &= contact[:, start+i+1].flatten() < 1
        if i+1 not in (1, round(1 / STEP), horizon):
            continue
        d = (xp - x[:, start+i+1].flatten(0, 1))[keep]
        angle = lambda a: a.abs().mean().item() * 180 / np.pi
        out[round((i+1)*STEP, 5)] = dict(
            n=len(d), distance_m=d[:, :2].norm(dim=-1).mean().item(),
            course_deg=angle(d[:, 2].sin().atan2(d[:, 2].cos())),
            surge_mps=d[:, 3].abs().mean().item(),
            heel_deg=angle(d[:, 10]), pitch_deg=angle(d[:, 11]),
            main_deg=angle(d[:, 12]), jib_deg=angle(d[:, 13]),
            scaled=(d[:, 3:].abs() / net.scale[:len(STATE)]).mean().item(),
        )
    return out


def run(args):
    torch.manual_seed(args.seed)
    train = load(args.data, "train", args.limit)
    valid = load(args.data, "validation")
    if train.teacher != valid.teacher:
        raise ValueError("Teacher mismatch")
    model = Dynamics(args.width, args.memory).to(args.device)
    model.increment_scale = errors().to(args.device) * (STEP / .1) ** .75
    ancestry = []
    if args.initial:
        initial = torch.load(args.initial, weights_only=True, map_location=args.device)
        if initial["dt"] != STEP:
            raise ValueError("Initial weights trained at a different step")
        if initial["teacher"] != train.teacher:
            raise ValueError("Cannot continue training on a different teacher")
        ancestry = initial.get("ancestry", []) + [initial["passages"]]
        model.load_state_dict(initial["model"])
    training = mirrored(batches(train, args.device))
    validation = batches(valid, args.device)
    print("Training", len(train.ids), "validation", len(valid.ids), "device", args.device)
    start = perf_counter()
    best = float("inf")
    for item in args.schedule.split(","):
        length, count, rate = item.split("/")
        horizon, count = int(length), int(count)
        step = updater(model, lambda: loss(model, training, horizon, args.batch),
                       float(rate), args.device == "cuda" and not args.no_graph)
        for n in range(1, count + 1):
            value = step()
            if n % args.report and n != count:
                continue
            accuracy = metrics(model, validation)
            long = metrics(model, validation, horizon=round(15 / STEP))[15.0]
            score = sum(m["scaled"] for m in accuracy.values())
            score += .15 * long["scaled"] + .002 * long["course_deg"] + .004 * long["distance_m"]
            score += .012 * long["heel_deg"] + .012 * accuracy[5.0]["heel_deg"]
            score += .003 * (accuracy[1.0]["main_deg"] + accuracy[1.0]["jib_deg"])
            if not np.isfinite(score):
                raise ValueError("Nonfinite predictions")
            progress = dict(h=horizon, step=n, wall=round(perf_counter() - start, 1),
                            loss=float(value), score=score, best=score < best, validation=accuracy, long=long)
            print(json.dumps(progress), flush=True)
            if score < best:
                best = score
                torch.save(dict(
                    model=model.state_dict(), width=args.width, memory=args.memory,
                    dt=STEP, seed=args.seed, teacher=train.teacher, passages=train.ids,
                    validation=valid.ids, metrics=accuracy, schedule=args.schedule,
                    ancestry=ancestry, batch=args.batch, long=long, best_stage=item, best_step=n,
                ), args.output)
        del step


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    parser.add_argument("data", nargs="+", type=Path)
    parser.add_argument("--device", default="cuda" if torch.cuda.is_available() else "cpu")
    parser.add_argument("--no-graph", action="store_true")
    parser.add_argument("--seed", type=int, default=17)
    parser.add_argument("--width", type=int, default=96)
    parser.add_argument("--memory", type=int, default=16)
    parser.add_argument("--batch", type=int, default=1024)
    parser.add_argument("--limit", type=int)
    parser.add_argument("--initial", type=Path)
    parser.add_argument("--schedule", default="1/2500/.003,4/3000/.001,12/2000/.0005,30/800/.00025")
    parser.add_argument("--report", type=int, default=250)
    run(parser.parse_args())
