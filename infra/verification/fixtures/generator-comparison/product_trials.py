"""Blocked host trials for the nine fixed ProductGraph implementations."""

import statistics

import metrics
from compare import digest, run

# Golden ordered (U V) T, computed offline with a separate binary32 rounding
# step after every multiply and add. The C driver also runs its own oracle.
EXPECTED = {
    "training": [40, 9, 17, -165, -5, 150, 129, 104, 201],
    "fractional": [
        4.3203125,
        -8.3828125,
        1.12890625,
        -22.408203125,
        41.919921875,
        -3.5,
        8,
        -12.53125,
        -2.5390625,
    ],
    "cancellation": [
        41943040,
        -16777220,
        8,
        6.5001220703125,
        27.50048828125,
        -52,
        -28.75,
        -53,
        91,
    ],
}


def orders():
    """Balance positions and immediate predecessors within complete blocks."""
    base = [0, 1, 8, 2, 7, 3, 6, 4, 5]
    for offset in range(9):
        order = [(i + offset) % 9 for i in base]
        yield order
        yield order[::-1]


def parse_trial(name, output):
    elapsed, *values = output.split()
    if int(elapsed) <= 0 or list(map(float.fromhex, values)) != EXPECTED[name]:
        raise ValueError(f"invalid {name} timing or product result")
    return int(elapsed)


def collect(output, pairs, observed, batch, name):
    """Reuse each original probe's executable. Run a fresh process per batch."""
    binaries = []
    for pair, probe in zip(pairs, observed, strict=True):
        binary = output / "-".join(pair) / "test"
        if (
            tuple(probe["linked"]["choices"]) != pair
            or digest(binary) != probe["executable_sha256"]
        ):
            raise ValueError(f"changed trial executable or assignment: {pair}")
        binaries.append(binary)

    blocks = list(orders())
    samples = [[] for _ in binaries]
    for order in blocks:
        for i in order:
            samples[i].append(parse_trial(name, run(binaries[i], name)))

    rows = []
    for pair, raw in zip(pairs, samples, strict=True):
        times = [t / batch for t in raw]
        summary = metrics.distribution(times)
        summary["mad"] = statistics.median(abs(t - summary["median"]) for t in times)
        rows.append({"choices": pair, "batch_ns": raw, "ns_per_step": summary})
    return {
        "input": name,
        "expected_W_row_major": EXPECTED[name],
        "order_by_row_index": blocks,
        "rows": rows,
    }


def summary(validation):
    lines = [
        "",
        "#### Frozen fits on unseen inputs",
        "",
        "| Input | Fit | Choice | Rank / 9 | Gap ns | Gap % | Disagreements / 36 | Ties |",
        "|---|---|---|---:|---:|---:|---:|---:|",
    ]
    for case in validation["held_out"]:
        for name, result in case["scores"].items():
            pairs = result["pair_counts"]
            lines.append(
                f"| {case['input']} | {name} | {' / '.join(result['chosen'])} | "
                f"{result['selected_rank']} | {result['observed_regret_ns']:.2f} | "
                f"{result['regret_percent']:.1f} | {pairs['discordant']} | "
                f"{pairs['tied_in_either']} |"
            )
    lines.extend(["", validation["scope"]])
    return lines
