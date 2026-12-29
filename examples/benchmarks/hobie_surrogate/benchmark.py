"""Extract a held-out forcing trace for Rumoca's in-process session_replay example."""

import argparse
import json
from pathlib import Path

import numpy as np

from columns import COMMANDS, STEP
from live import common_outputs


def benchmark(path, mode):
    if mode == "network":
        from verify_export import trace, vector
        inputs = vector("weather", 11) + vector("command", 18)
        outputs = vector("state", 47) + vector("geometry", 350)
        rows = trace(path)
    else:
        with np.load(path, allow_pickle=False) as data:
            rows = data["commands"]
        inputs, outputs = COMMANDS, common_outputs()
    return dict(dt=STEP, inputs=inputs, outputs=outputs, rows=rows.tolist())


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("passage", type=Path)
    parser.add_argument("mode", choices=("network", "live"))
    parser.add_argument("out", type=Path)
    args = parser.parse_args()
    args.out.write_text(json.dumps(benchmark(args.passage, args.mode), allow_nan=False))
