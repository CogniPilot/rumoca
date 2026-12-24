"""Compare per-node and per-invocation GPU time in paired CUDA graph traces."""

import argparse
from collections import defaultdict
import json
from pathlib import Path
import sqlite3
from statistics import median


NODE_INDEX_MASK = (1 << 32) - 1


def load_trace(path):
    with sqlite3.connect(f"{path.resolve().as_uri()}?mode=ro", uri=True) as database:
        launches = database.execute("""
            SELECT runtime.start
            FROM CUPTI_ACTIVITY_KIND_RUNTIME AS runtime
            JOIN StringIds AS names ON runtime.nameId = names.id
            WHERE names.value LIKE 'cudaGraphLaunch_%'
            ORDER BY runtime.start
        """).fetchall()
        if len(launches) != 2:
            raise ValueError(f"Expected two graph launches in {path}. Capture one paired step.")
        warp_start, rumoca_start = (row[0] for row in launches)
        rows = database.execute("""
            SELECT k.graphNodeId, names.value, k.start, k.end,
                   k.gridX, k.gridY, k.gridZ, k.blockX, k.blockY, k.blockZ,
                   k.dynamicSharedMemory
            FROM CUPTI_ACTIVITY_KIND_KERNEL AS k
            JOIN StringIds AS names ON k.demangledName = names.id
            WHERE k.start >= ?
            ORDER BY k.start, k.end, k.graphNodeId
        """, (warp_start,)).fetchall()
    graphs = defaultdict(list), defaultdict(list)
    graph_ids = set(), set()
    for cuda_id, name, start, end, *launch in rows:
        if not cuda_id or end <= start or start < rumoca_start < end:
            raise ValueError(f"Unpaired or invalid kernel event in {path}")
        side = int(start >= rumoca_start)
        graph_ids[side].add(cuda_id >> 32)
        graphs[side][cuda_id & NODE_INDEX_MASK].append((name, launch, end - start))
    if any(len(ids) != 1 for ids in graph_ids) or graph_ids[0] == graph_ids[1]:
        raise ValueError(f"Expected one distinct CUDA graph identity per engine in {path}")
    return graphs


def paired_nodes(paths):
    samples = defaultdict(list)
    for path in paths:
        warp, rumoca = load_trace(path)
        if warp.keys() != rumoca.keys() or (samples and warp.keys() != samples.keys()):
            raise ValueError(f"CUDA graph node inventory differs in {path}")
        for node in warp:
            if len(warp[node]) != len(rumoca[node]):
                raise ValueError(f"Different invocation counts for node {node} in {path}")
            pairs = list(zip(warp[node], rumoca[node], strict=True))
            if any(left[1] != right[1] for left, right in pairs):
                raise ValueError(f"Different launch dimensions for node {node} in {path}")
            if samples[node] and [(left[0], right[0], left[1]) for left, right in pairs] != [
                (left[0], right[0], left[1]) for left, right in samples[node][0]
            ]:
                raise ValueError(f"Kernel identity, dimensions, or invocation count changed for node {node} in {path}")
            samples[node].append(pairs)
    return samples


def summarize(node, samples):
    warp_name = samples[0][0][0][0]
    rumoca_name = samples[0][0][1][0]
    totals = [(sum(left[2] for left, _ in sample), sum(right[2] for _, right in sample))
              for sample in samples]
    counts = len(samples[0])
    deltas = [median(sample[i][1][2] - sample[i][0][2] for sample in samples)
              for i in range(counts)]
    worst = max(range(counts), key=deltas.__getitem__)
    return dict(
        node=node, warp_kernel=warp_name, rumoca_kernel=rumoca_name, invocations=counts,
        launch=samples[0][0][0][1], traces=len(samples),
        warp_us=median(before for before, _ in totals) / 1e3,
        rumoca_us=median(after for _, after in totals) / 1e3,
        paired_delta_us=median(after - before for before, after in totals) / 1e3,
        worst_invocation=worst + 1, worst_invocation_delta_us=deltas[worst] / 1e3,
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("traces", type=Path, nargs="+", help="Nsight Systems SQLite exports of paired steps")
    parser.add_argument("--require-no-slower", action="store_true",
                        help="Fail when any matched invocation has a positive median paired delta")
    args = parser.parse_args()
    report = [summarize(node, samples) for node, samples in paired_nodes(args.traces).items()]
    for entry in sorted(report, key=lambda row: (-row["paired_delta_us"], row["node"])):
        print(json.dumps(entry))
    if args.require_no_slower and any(row["worst_invocation_delta_us"] > 0 for row in report):
        raise SystemExit("At least one Rumoca kernel invocation is slower")


if __name__ == "__main__":
    main()
