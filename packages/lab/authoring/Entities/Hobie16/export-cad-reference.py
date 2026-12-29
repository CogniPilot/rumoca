"""Extract the Blender hull sections and assembly reference for FreeCAD."""

from collections import defaultdict
from pathlib import Path
import json
import sys

import bpy


def point(vertex, obj):
    return tuple(round(value * 1000, 3) for value in obj.matrix_world @ vertex.co)


def hull_sections(obj):
    """Trace each station's perimeter from the side faces of the hull mesh."""
    vertices = [point(vertex, obj) for vertex in obj.data.vertices]
    edges = defaultdict(set)
    for polygon in obj.data.polygons:
        ring = [vertices[index] for index in polygon.vertices]
        if len({vertex[0] for vertex in ring}) == 1:
            continue  # The caps contain internal edges.
        for a, b in zip(ring, ring[1:] + ring[:1]):
            if a[0] == b[0] and a != b:
                edges[a[0]].add(tuple(sorted((a[1:], b[1:]))))

    sections = []
    for station, boundary in sorted(edges.items()):
        neighbors = defaultdict(list)
        for a, b in boundary:
            neighbors[a].append(b)
            neighbors[b].append(a)
        if any(len(links) != 2 for links in neighbors.values()):
            raise ValueError(f"Hull station {station} mm has an open profile")
        start = max(neighbors, key=lambda point: (point[1], point[0]))
        profile = [start]
        previous, current = start, max(neighbors[start])
        while current != start:
            profile.append(current)
            previous, current = current, next(point for point in neighbors[current] if point != previous)
        if len(profile) != len(neighbors):
            raise ValueError(f"Hull station {station} mm has disjoint profiles")
        sections.append([station, profile])
    return sections


def triangles(obj):
    obj.data.calc_loop_triangles()
    vertices = [point(vertex,obj) for vertex in obj.data.vertices]
    return [[vertices[index] for index in face.vertices] for face in obj.data.loop_triangles]


output = Path(sys.argv[sys.argv.index("--") + 1])
hulls = bpy.data.objects["HobieHulls"]
port = bpy.data.objects["Port_hull"]
parts = {
    "Port hull": [port],
    "Starboard hull": [bpy.data.objects["Starboard_hull"]],
    "Crossbeams": [obj for obj in hulls.children if obj not in {port,bpy.data.objects["Starboard_hull"]}],
    "Mast": [bpy.data.objects["Hobie mast"]],
    "Mainsail": [bpy.data.objects["Mainsail"]],
    "Jib": [bpy.data.objects["Jib"]],
}
included = {obj for objects in parts.values() for obj in objects}
parts["Deck and rigging"] = [obj for obj in bpy.context.scene.objects if obj.type == "MESH" and obj not in included]
output.write_text(json.dumps({
    "sections": hull_sections(port),
    "reference": {name: [face for obj in objects for face in triangles(obj)] for name, objects in parts.items()},
}, separators=(",", ":")), encoding="utf-8")
