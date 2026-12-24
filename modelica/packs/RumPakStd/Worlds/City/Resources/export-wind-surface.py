"""Extract closed building envelopes from the rendered City GLB for Rumoca.Meshing."""

from collections import defaultdict
from math import ceil, floor
from pathlib import Path
import sys

import bpy
import bmesh
from mathutils import Vector
from mathutils.bvhtree import BVHTree


def roof_columns(buildings, spacing):
    columns = {}
    for building in buildings:
        vertices = [building.matrix_world @ vertex.co for vertex in building.data.vertices]
        faces = [tuple(face.vertices) for face in building.data.polygons]
        surface = BVHTree.FromPolygons(vertices, faces)
        starts = [floor(min(p[axis] for p in vertices) / spacing) for axis in range(2)]
        stops = [ceil(max(p[axis] for p in vertices) / spacing) for axis in range(2)]
        sky = max(p.z for p in vertices) + 1
        for i in range(starts[0], stops[0]):
            for j in range(starts[1], stops[1]):
                ray = Vector(((i + .5) * spacing, (j + .5) * spacing, sky))
                point, _, _, _ = surface.ray_cast(ray, Vector((0, 0, -1)))
                if point is not None and point.z > 1:
                    columns[i, j] = max(columns.get((i, j), 0), ceil(point.z / spacing))
    return columns


def wall_tiles(columns):
    """Collect only exterior faces of the union, including the ground cap."""
    tiles = defaultdict(set)
    for (i, j), top in columns.items():
        tiles[2, 0, -1].add((i, j))
        tiles[2, top, 1].add((i, j))
        for axis, sign, ii, jj, plane, along in (
            (0, -1, i-1, j, i, j),
            (0, 1, i+1, j, i+1, j),
            (1, -1, i, j-1, j, i),
            (1, 1, i, j+1, j+1, i),
        ):
            for height in range(columns.get((ii, jj), 0), top):
                tiles[axis, plane, sign].add((along, height))
    return tiles


def close_edge_contacts(columns):
    """Fill single-tile diagonal gaps that would join two solids at an edge."""
    changed = True
    while changed:
        changed = False
        origins = {(i + dx, j + dy) for i, j in columns for dx in (0,-1) for dy in (0,-1)}
        for i, j in sorted(origins):
            first = [(i,j), (i+1,j+1)]
            second = [(i+1,j), (i,j+1)]
            for high, low in ((first,second), (second,first)):
                height = min(columns.get(point,0) for point in high)
                bridge = max(low, key=lambda point: columns.get(point,0))
                if columns.get(bridge,0) < height:
                    columns[bridge] = height
                    changed = True


def write_surface(filename, tiles, spacing):
    mesh = bmesh.new()
    vertices = {}
    for (axis, plane, sign), occupied in sorted(tiles.items()):
        axes = [i for i in range(3) if i != axis]
        for u,v in sorted(occupied):
            corners = []
            for a,b in ((u,v), (u+1,v), (u+1,v+1), (u,v+1)):
                point = [0] * 3
                point[axis],point[axes[0]],point[axes[1]] = plane,a,b
                key = tuple(point)
                if key not in vertices:
                    vertices[key] = mesh.verts.new([coordinate * spacing for coordinate in point])
                corners.append(vertices[key])
            if sign * (-1 if axis == 1 else 1) < 0:
                corners.reverse()
            mesh.faces.new(corners)
    if any(not edge.is_manifold for edge in mesh.edges):
        raise ValueError("The exported building envelope must be watertight")
    mesh.normal_update()
    bmesh.ops.dissolve_limit(mesh, angle_limit=.001, verts=list(mesh.verts), edges=list(mesh.edges))
    bmesh.ops.triangulate(mesh, faces=list(mesh.faces))
    mesh.normal_update()
    if any(not edge.is_manifold for edge in mesh.edges):
        raise ValueError("Simplification opened an edge in the building envelope")
    with filename.open("w", encoding="ascii") as file:
        print("solid City_building_envelopes", file=file)
        for face in mesh.faces:
            print(" facet normal", *face.normal, "\n  outer loop", file=file)
            for vertex in face.verts:
                print("   vertex", *vertex.co, file=file)
            print("  endloop\n endfacet", file=file)
        print("endsolid City_building_envelopes", file=file)
    mesh.free()


asset, output = map(Path, sys.argv[sys.argv.index("--")+1:])
bpy.ops.wm.read_factory_settings(use_empty=True)
bpy.ops.import_scene.gltf(filepath=str(asset.resolve()))
buildings = [obj for obj in bpy.context.scene.objects if obj.type == "MESH" and obj.name.endswith("building")]
columns = roof_columns(buildings, 1.0)
if not columns:
    raise ValueError("The City GLB includes no labeled building surfaces")
close_edge_contacts(columns)
write_surface(output, wall_tiles(columns), 1.0)
print(f"Exported a wind surface from {len(buildings)} GLB building meshes and {len(columns)} sampled roof columns")
