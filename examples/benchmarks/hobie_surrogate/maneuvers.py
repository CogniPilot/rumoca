"""Reproducible controller traces, independent of the simulator and its predictions."""

import numpy as np

from columns import COMMANDS, STEP


def passage(seed, seconds=60, method=0):
    """Use a new weather realization and new command schedule for each passage."""
    rng = np.random.default_rng(seed)
    n = round(seconds / STEP)
    t = STEP * np.arange(n)
    uniform = rng.uniform
    default = seed % 7 == 0
    speed = 5.1445 if default else uniform(1.6, 9.6)
    bearing = np.arctan2(1.9106, 4.7766) if default else uniform(-np.pi, np.pi)
    state = 0.45 if default else uniform(0, 0.85)

    def noise(period, low, high, hold=False):
        steps = max(1, round(period / STEP))
        x = np.arange(0, n + steps, steps)
        y = uniform(low, high, len(x))
        if hold:
            return y[np.arange(n) // steps]
        return np.interp(t / STEP, x, y)

    if seed % 4 == 1:
        bearing += noise(9, -0.32, 0.32)
        speed *= noise(7, 0.75, 1.14)
    helm = noise(uniform(1.6, 6), -1, 1, hold=seed % 3 == 1)
    if seed % 5 == 0:
        helm *= 0.15
    if seed % 5 == 2:
        helm = np.where((t % 19 >= 7) & (t % 19 < 11), np.sign(helm), 0.0)
    # Send short winch pulses so that the sheet visits intermediate lengths.
    winch = noise(2, -1, 1, hold=True)
    winch[t % 2 >= uniform(0.35, 1.7)] = 0
    if seed % 6 == 0:
        winch[:] = 0
    auto = float(seed % 11 == 1)
    if seed % 11 == 3:
        auto = (t % 24 < 9).astype(float)
    data = dict(
        sceneWindEast=speed * np.cos(bearing), sceneWindNorth=speed * np.sin(bearing),
        sceneSeaState=state, helm=helm, winch=winch, autopilot=auto,
        vang=noise(6, 0, 1), downhaul=noise(7, 0, 1), outhaul=noise(6, 0, 1),
        sailVortexLattice=method, deckManual=1.0 * (noise(14, 0, 1, True) > 0.50),
        jibManual=1.0 * (noise(11, 0, 1, True) > 0.58), tackAssist=float(rng.random() > .25),
        crewManual=1.0 * (noise(15, 0, 1, True) > 0.55),
        traveler=noise(8, 0, 1), lead=noise(5, 0, 0.88), jib=noise(4, -1, 1),
        halyard=noise(6, 0, 1), foreAft=noise(5, -0.72, 0.72),
        outboard=noise(4, -1, 1), showCrew=1,
    )
    if seed % 4 == 0:
        data.update(deckManual=0, crewManual=0, jibManual=0, tackAssist=1,
                    vang=0.5, downhaul=0.5, outhaul=0.65, halyard=0.55)
    return np.column_stack([np.broadcast_to(data[k], n) for k in COMMANDS])
