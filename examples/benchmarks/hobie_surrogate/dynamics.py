"""Training graph for the sampled Modelica state transition, in SI units."""

import numpy as np
import torch
from torch import nn

from columns import COMMANDS, OBSERVED, STEP
from passages import columns, plant, select

# Rates, coordinates, moving rig, crew and four actuators. Keep the public
# heading unwrapped and expressed as a rotation from east towards north.
STATE = """
surge sway yawRate vertical rollRate pitchRate heave heel pitch
mainTrim jibTrim trimRate[1] trimRate[2] mastRotation boomElevation
mainCar travelerVelocity travelerLine linePaid[1] linePaid[2] linePaid[3]
jibSheet actualJibCar crewX crewY rudder payout mainClewOffset
""".split()
POSITION = ["east", "north", "heading"]
FIELD = """
windEast windNorth currentEast currentNorth orbitalEast orbitalNorth orbitalUp
waveHeight
""".split()
CONTROL = """
helm winch autopilot vang downhaul outhaul sailVortexLattice deckManual
jibManual tackAssist crewManual traveler lead jib halyard foreAft outboard sceneSeaState
""".split()
INPUT_INDEX = select(COMMANDS, " ".join(CONTROL))
# Mean and slopes alongside the local value. Two hulls, 12 stations each.
N_FIELD = len(FIELD) + 3
N_CONTEXT = 17 + 16
N_FEATURES = 28 + N_CONTEXT + len(CONTROL)


def named_states(table, names):
    keys = [s if s in OBSERVED else "system.plant." + s for s in names]
    return columns(table, " ".join(keys))


def dataset(passages):
    table = passages.states
    water = plant(table, "hydroSectionWater", 2, 12)
    avg = lambda x: x.mean((-1, -2), keepdims=False)[..., None]
    field = np.concatenate([
        named_states(table, FIELD), avg(water),
        avg(water[..., 8:]) - avg(water[..., :4]),
        avg(water[..., 0:1, :]) - avg(water[..., 1:2, :]),
    ], -1)
    return (named_states(table, POSITION + STATE),
            np.concatenate([field[:, :-1], passages.commands[..., INPUT_INDEX]], -1))


# Affine state and increment scalings keep the optimizer in a useful range.
# Heave is relative to the sea when presented to the encoder.
SCALE = [
    3, .6, .37, .6, .3, .26, .22, .24, .17,
    .76, .85, .68, 1.7, .78, .15, .72, .68, .77, .56, .92, .92,
    .36, .25, .4, 1.25, .36, .24, .08,
]
OFFSET = [
    1.5, 0, 0, 0, 0, 0, .24, 0, 0, 0, 0, 0, 0, 0, .08, 0, 0,
    1.1, 1, 1.45, 1.45, .4, .62, 0, 0, 0, .25, -.02,
]
CONTROL_OFFSET = [0, 0, 0, .5, .5, .65, 0, 0, 0, 1, 0, .2, .5, 0, .55, 0, 0, .45]
CONTROL_SCALE = [1, 1, 1, .5, .5, .5, 2, 1, 1, 1, 1, .6, .4, 1, .5, .72, 1, .45]
# Six velocities and the rig variables through payout. Integrate coordinates
# from the new velocities. The outhaul has a known first-order response.
CARRY = [
    1, .80, .82, .70, .83, .75,
    .98, .95, .60, .34, .95, .87, .98, .2, .94, .96, .93, .93,
    .90, .88, .96, .97, .62, .97,
]
DELTA = [
    .09, .20, .11, .35, .16, .15,
    .09, .2, .52, 1.25, .15, .054, .055, .39, .18, .13, .28, .28,
    .08, .095, .058, .12, .22, .05,
]
LOW = [
    -6, -4.5, -1.9, -3, -2.6, -2, -2, -1.5, -1.1,
    -1.60, -1.85, -5, -10, -1.7, -.15, -.92, -3.5, .06, .1, .05, .05,
    0, .40, -.72, -2.10, -.58, .012, -.117,
]
HIGH = [
    16, 4.5, 1.9, 3, 2.6, 2, 3, 1.5, 1.1,
    1.60, 1.85, 5, 10, 1.7, 1, .92, 3.5, 1.92, 3, 3.5, 3.5,
    1, .88, .72, 2.10, .58, .59, .063,
]


def local_vectors(forcing, heading):
    c, s = heading.cos(), heading.sin()
    a, b = forcing[..., :6:2], forcing[..., 1:6:2]
    return a * c + b * s, b * c - a * s


def signals(x, field):
    """Resolve wind, drift and orbital motion in heading axes at the current pose."""
    a, b = local_vectors(field, x[..., 2:3])
    u = a[..., 0:1] - a[..., 1:2] - x[..., 3:4]
    v = b[..., 0:1] - b[..., 1:2] - x[..., 4:5]
    w = (u.square() + v.square() + 1e-4).sqrt()
    return torch.cat([u / 5, v / 5, w / 5, u / w, v / w, a[..., 2:], b[..., 2:]], -1)


def rig_features(z, u, v, rel_u, rel_v):
    # Signed wind components in each moving sail and approximate sheet spans.
    a, b, lift = z[..., 9], z[..., 10], z[..., 14]
    am = -a.sin() * u + a.cos() * v
    aj = -b.sin() * u + b.cos() * v
    span = ((1.78 - 1.96 * a.cos()).square() +
            (z[..., 15] + 1.96 * a.sin()).square() +
            (.365 + 1.96 * lift).square()).sqrt()
    stretch = span - z[..., 18]
    limit = .285 + 1.96 * (z[..., 26] - .012) / .44
    side = 1.8 * b.sin()
    xj = 1.74 - 1.8 * b.cos()
    port = (xj.square() + (z[..., 22] + side).square() + .16).sqrt() - z[..., 19]
    star = (xj.square() + (z[..., 22] - side).square() + .16).sqrt() - z[..., 20]
    slip = rel_v - 2.42 * z[..., 2] + rel_u * z[..., 25]
    return torch.stack((
        am, aj, am * am.abs(), aj * aj.abs(), am * (u * a.cos() + v * a.sin()),
        aj * (u * b.cos() + v * b.sin()), (span - limit) * 3,
        stretch * 12, stretch.clamp_min(0) * 60, port * 4, star * 4,
        (z[..., 9] - z[..., 13]) * 10, slip, slip * slip.abs(),
        rel_v * rel_v.abs(), rel_u.abs() * z[..., 25],
    ), -1)


def features(x, forcing, scale, offset):
    z = x[..., 3:]
    env = signals(x, forcing)
    u, v, w, _, _, orbital_u, orbital_v = env.unbind(-1)
    depth = z[..., 6] - forcing[..., 7]
    rel_u = z[..., 0] - orbital_u
    rel_v = z[..., 1] - orbital_v
    rudder = z[..., 25]
    sea = torch.stack((
        forcing[..., 6], (z[..., 6] - forcing[..., 8] - .24) * 4,
        forcing[..., 9] * 3, forcing[..., 10] * 5,
        rel_u * rudder, rel_u.abs() * rel_v, rel_u.abs() * z[..., 2],
        rel_u * rel_u.abs() / 12, u * w, v * w,
    ), -1)
    ctrl = forcing[..., N_FIELD:]
    deck, jib, crew = ctrl[..., 7:8], ctrl[..., 8:9], ctrl[..., 10:11]
    eff = torch.cat((ctrl[..., :11], deck * ctrl[..., 11:13], jib * ctrl[..., 13:14],
                     ctrl[..., 14:15], crew * ctrl[..., 15:17], ctrl[..., 17:]), -1)
    rig = rig_features(z, u, v, rel_u, rel_v)
    raw = torch.cat((z[..., :6], depth.unsqueeze(-1), z[..., 7:], env, sea, rig, eff), -1)
    return ((raw - offset) / scale).clamp(-5, 5)


def slew(x, target, limit, tau):
    # Exact flow of a rate-limited first-order actuator over one interval.
    d = target - x
    ramp = (d.abs() / limit - tau).clamp(0, STEP)
    remaining = d - d.sign() * limit * ramp
    return target - remaining * torch.exp((ramp - STEP) / tau)


def advance(x, forcing, learned, low, high):
    z, c = x[..., 3:], forcing[..., N_FIELD:]
    new_v = learned[..., :6].clamp(low[:6], high[:6])
    angles = z[..., 6:9] + .5 * STEP * (z[..., 3:6] + new_v[..., 3:6])
    manual = c[..., 2] < .5
    rudder = torch.where(manual, z[..., 25] + (c[..., 0] * .54 - z[..., 25]) *
                         (1 - np.exp(-STEP / .2)), learned[..., 22])
    payout = torch.where(manual, z[..., 26] + STEP * .24 * c[..., 1], learned[..., 23])
    clew = z[..., 27] + ((c[..., 5] - .65) * .18 - z[..., 27]) * (1 - np.exp(-STEP / .22))
    crew = c[..., 10] > .5
    exact = torch.stack((
        torch.where(c[..., 8] > .5, slew(z[..., 21], 1 - c[..., 13].abs(), .7, .5),
                    learned[..., 18]),
        torch.where(c[..., 7] > .5, slew(z[..., 22], c[..., 12].clamp(.4, .88), .4, .38),
                    learned[..., 19]),
        torch.where(crew, slew(z[..., 23], c[..., 15], .90, .22), learned[..., 20]),
        torch.where(crew, slew(z[..., 24], c[..., 16] * 2.10, 1.8, .22), learned[..., 21]),
        rudder, payout, clew,
    ), -1)
    trim = z[..., 9:11] + .5 * STEP * (z[..., 11:13] + learned[..., 8:10])
    trim = trim + .15 * (learned[..., 6:8] - trim)
    next_z = torch.cat([new_v, angles, trim, learned[..., 8:18], exact], -1).clamp(low, high)
    yaw = x[..., 2] + .5 * STEP * (z[..., 2] + new_v[..., 2])
    mid = .5 * (x[..., 2] + yaw)
    u, v = (.5 * (z[..., :2] + new_v[..., :2])).unbind(-1)
    velocity = torch.stack((mid.cos() * u - mid.sin() * v, mid.sin() * u + mid.cos() * v), -1)
    en = x[..., :2] + STEP * (forcing[..., 2:4] + velocity)
    return torch.cat((en, yaw.unsqueeze(-1), next_z), -1)


class Dynamics(nn.Module):
    """Bounded recurrent memory alongside measured motion and rig states."""

    def __init__(self, width=96, memory=16):
        super().__init__()
        self.width, self.memory = width, memory
        self.a = nn.Linear(N_FEATURES + memory, width)
        self.b = nn.Linear(width, width)
        self.out = nn.Linear(width, len(DELTA) + memory)
        self.linear = nn.Linear(N_FEATURES, len(DELTA), bias=False)
        nn.init.zeros_(self.linear.weight)
        self.out.weight.data.mul_(.25)
        self.out.bias.data.zero_()
        # Convert the persistence and residual scales from the 100 ms prior.
        fraction = STEP / .1
        carry = [x ** fraction for x in CARRY]
        delta = [s * ((1 - x ** fraction) / (1 - x) if x != 1 else fraction)
                 for s, x in zip(DELTA, CARRY, strict=True)]
        for name, values in (
            ("scale", SCALE + [1] * N_CONTEXT + CONTROL_SCALE),
            ("offset", OFFSET + [0] * N_CONTEXT + CONTROL_OFFSET),
            ("carry", carry), ("delta", delta), ("low", LOW), ("high", HIGH),
        ):
            self.register_buffer(name, torch.tensor(values, dtype=torch.float32))

    def forward(self, x, forcing, memory):
        data = features(x, forcing, self.scale, self.offset)
        hidden = self.a(torch.cat((data, memory), -1)).tanh()
        y = self.out(self.b(hidden).tanh())
        next_h = y[..., len(DELTA):].tanh()
        prev = torch.cat([x[..., 3:9], x[..., 12:30]], -1)
        learned = self.carry * prev + self.delta * (self.linear(data) + y[..., :len(DELTA)])
        return advance(x, forcing, learned, self.low, self.high), next_h
