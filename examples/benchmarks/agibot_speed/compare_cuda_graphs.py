"""Compare CUDA DOT launch parameters, memory nodes, and dependency edges."""

import argparse
from collections import Counter
import json
from pathlib import Path
import re


CLUSTER = re.compile(r"^subgraph cluster_(\d+) \{", re.MULTILINE)
NODE = re.compile(
    r'^"graph_(\d+)_node_(\d+)"\[[^\n]*?label="\{\s*([A-Z_]+)\b(.*?)"\];',
    re.MULTILINE | re.DOTALL,
)
EDGE = re.compile(
    r'^"graph_(\d+)_node_(\d+)" -> "graph_(\d+)_node_(\d+)"(?: \[([^]]+)\])?;',
    re.MULTILINE,
)
KERNEL_NAME = re.compile(r"(\| \{ID \| \d+ \| )(\w+)(?=\\<)")


def read_graph(path):
    source = path.read_text()
    order = {graph: index for index, graph in enumerate(CLUSTER.findall(source))}
    nodes = {}
    entries = {}
    for graph, index, kind, label in NODE.findall(source):
        node = order[graph], int(index)
        label = re.sub(r"0x[\da-fA-F]+", "<address>", label)
        label = re.sub(r"\s*\(topoId: \d+\)", "", label)
        label = re.sub(r"graph_(\d+)", lambda match: f"graph_{order[match[1]]}", label)
        if kind == "KERNEL":
            names = KERNEL_NAME.findall(label)
            if len(names) != 1:
                raise RuntimeError(f"Expected one verbose kernel label in {path}")
            entries[node] = names[0][1]
            label = KERNEL_NAME.sub(r"\1<entry>", label)
        nodes[node] = kind, label
    edges = Counter(((order[left], int(li)), (order[right], int(ri)), props)
                    for left, li, right, ri, props in EDGE.findall(source))
    if not order or not nodes or not edges:
        raise RuntimeError(f"Expected a verbose CUDA graph with dependency edges in {path}")
    if any(left not in nodes or right not in nodes for left, right, _ in edges):
        raise RuntimeError(f"CUDA graph has an edge with a missing endpoint in {path}")
    return nodes, edges, entries


def compare(directory, scene, include_entries=False):
    warp, warp_edges, warp_entries = read_graph(directory / f"{scene}-warp.dot")
    rumoca, rumoca_edges, rumoca_entries = read_graph(directory / f"{scene}-rumoca.dot")
    different = sorted(node for node in warp.keys() | rumoca.keys() if warp.get(node) != rumoca.get(node))
    report = dict(
        scene=scene,
        warp_nodes=Counter(kind for kind, _ in warp.values()),
        rumoca_nodes=Counter(kind for kind, _ in rumoca.values()),
        warp_edges=sum(warp_edges.values()),
        rumoca_edges=sum(rumoca_edges.values()),
        first_different_node=different[0] if different else None,
        static_deployment_matches=not different and warp_edges == rumoca_edges,
    )
    if include_entries and report["static_deployment_matches"]:
        counts = Counter((entry, rumoca_entries[node]) for node, entry in warp_entries.items()
                         if entry != rumoca_entries[node])
        report["replaced_entries"] = [dict(warp=warp_entry, rumoca=rumoca_entry, launches=count)
                                      for (warp_entry, rumoca_entry), count in sorted(counts.items())]
    return report


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("graphs", type=Path, help="Graph directory from inertia_rollout.py")
    parser.add_argument("--scene", choices=("free", "collision", "contact"),
                        help="Compare a single scene (default: AgiBot free and collision)")
    parser.add_argument("--entries", action="store_true", help="Report replaced kernel entry pairs and launch counts")
    args = parser.parse_args()
    scenes = (args.scene,) if args.scene is not None else ("free", "collision")
    reports = [compare(args.graphs, scene, args.entries) for scene in scenes]
    for report in reports:
        print(json.dumps(report), flush=True)
    if not all(report["static_deployment_matches"] for report in reports):
        raise SystemExit("CUDA graph deployment differs")


if __name__ == "__main__":
    main()
