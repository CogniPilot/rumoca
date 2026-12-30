"""Extract a repeatable signal timeline from a Modelica TrafficLights trace."""

import argparse
import csv
import json
import math
from pathlib import Path

ASPECTS = {1: "Red", 2: "Amber", 3: "Green"}


def seconds(microseconds):
    return microseconds // 1_000_000 if microseconds % 1_000_000 == 0 else microseconds / 1_000_000


def signal_cycle(trace):
    rows = csv.reader(trace)
    if next(rows, None) != ["time", "northSouth", "eastWest", "cycleTime"]:
        raise ValueError("Expected a TrafficLights trace")
    timeline = {}
    for index, row in enumerate(rows, 2):
        try:
            time, ns, ew, cycle = map(float, row)
            if (not math.isfinite(time) or not math.isfinite(cycle) or
                    ns not in ASPECTS or ew not in ASPECTS or 1 not in (ns, ew)):
                raise ValueError("Invalid time or conflicting signals")
            # Near-coincident samples bracket an event. Keep the committed state.
            tick = math.floor(time * 1_000_000 + 0.5)
            if timeline and tick < next(reversed(timeline)):
                raise ValueError("Time decreased")
            timeline[tick] = cycle, ASPECTS[ns], ASPECTS[ew]
        except ValueError as error:
            raise ValueError(f"Invalid signal trace at CSV line {index}") from error

    wraps = []
    previous = math.inf
    for tick, (cycle, _, _) in timeline.items():
        if cycle < previous:
            wraps.append(tick)
        previous = cycle
    if len(wraps) < 3 or wraps[0] != 0 or wraps[2] != 2 * wraps[1]:
        raise ValueError("Expected two complete, equal cycles starting at zero")
    period = wraps[1]

    def transitions(start):
        phases = []
        for tick, (_, ns, ew) in timeline.items():
            if start <= tick < start + period and (not phases or phases[-1][1:] != [ns, ew]):
                phases.append([seconds(tick - start), ns, ew])
        return phases

    phases = transitions(0)
    if phases != transitions(period):
        raise ValueError("The simulated phases differ between cycles")
    return {"period": seconds(period), "phases": phases}


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("trace", type=Path, help="TrafficLights trace CSV")
    parser.add_argument("output", type=Path, help="Path to signal-cycle.json")
    args = parser.parse_args()
    with args.trace.open(encoding="utf-8", newline="") as source:
        cycle = signal_cycle(source)
    args.output.write_text(json.dumps(cycle, separators=(",", ":")) + "\n", encoding="utf-8")
