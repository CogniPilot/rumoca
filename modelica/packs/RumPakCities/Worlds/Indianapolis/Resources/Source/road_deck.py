"""Bake the same road decks into visual tiles and the Modelica wheel surface."""

from collections import defaultdict
import json
import math

import numpy as np
from PIL import Image
from shapely import STRtree, box
from shapely.geometry import Point, Polygon

from gltf import Scene
from materials import SURFACE_SPANS
from road_profile import RoadProfile


def facets(quad):
    a, b, c, d = quad
    return (a, b, c), (a, c, d)


def strip(scene, material, quad):
    world = [(east, up, -north) for east, north, up in quad]
    span = SURFACE_SPANS.get(material, 2.1)
    uv = [(east / span, -north / span) for east, north, _ in quad]
    if material == "Concrete":
        a, b, c, _ = np.asarray(quad)
        east, north, up = np.cross(b - a, c - a)
        if abs(up) < max(abs(east), abs(north)):
            axis = 1 if abs(east) > abs(north) else 0
            uv = [(point[axis] / span, -point[2] / span) for point in quad]
    scene.quad(material, world, uv)


def draw_span(scene, road, station):
    width = road.width
    strip(scene, "Asphalt", road.strip(station, -width, width))
    shoulder = .65 if road.highway else 1.15
    outer = width + shoulder
    strip(scene, "Concrete", road.strip(station, outer, -outer, -.75))
    for side in (-1, 1):
        inner, edge = width * side, outer * side
        strip(scene, "Asphalt" if road.highway else "Walks", road.strip(station, inner, edge, .025))
        wall, rise = edge + side * .26, .76
        strip(scene, "Concrete", road.strip(station, edge, wall, rise))
        for offset in (edge, wall):
            strip(scene, "Concrete", (road.edge(station, offset, -.75), road.edge(station + 1, offset, -.75),
                                      road.edge(station + 1, offset, rise), road.edge(station, offset, rise)))
        if road.highway:
            strip(scene, "Centerline" if (side > 0) != road.reverse else "Paint",
                  road.strip(station, inner - .065, inner + .065, .035))
    if int(road.stations[station] // 6) % 3 == 0:
        for lane in range(1, road.lanes):
            center = -width + 2 * width * lane / road.lanes
            strip(scene, "Paint" if road.highway else "Centerline", road.strip(station, center - .08, center + .08, .014))


def clip_edge(vertices, axis, bound, direction):
    result = []
    if not vertices:
        return result
    previous = vertices[-1]
    for vertex in vertices:
        inside = (vertex[axis] - bound) * direction >= 0
        was_inside = (previous[axis] - bound) * direction >= 0
        if inside != was_inside:
            ratio = (bound - previous[axis]) / (vertex[axis] - previous[axis])
            cut = [a + (b - a) * ratio for a, b in zip(previous, vertex)]
            cut[axis] = bound
            result.append(cut)
        if inside:
            result.append(vertex)
        previous = vertex
    return result


def clip_face(rows, bounds):
    west, south, east, north = bounds
    vertices = [(*position, *uv) for position, _, uv in rows]
    for axis, boundary, direction in ((0, west, 1), (0, east, -1), (2, -north, 1), (2, -south, -1)):
        vertices = clip_edge(vertices, axis, boundary, direction)
    for i in range(1, len(vertices) - 1):
        yield (vertices[0], vertices[i], vertices[i + 1])


def plane_coefficients(face):
    a, b, c = np.asarray(face)
    u, v = b - a, c - a
    inverse = np.linalg.inv(np.column_stack((u[:2], v[:2])))
    return (*a, *inverse.ravel(), u[2], v[2])


class DeckContact:
    cell_size = 48

    def __init__(self, faces):
        self.faces = list(faces)
        positions = np.array(self.faces)
        self.lower = np.floor(positions[:, :, :2].min(axis=(0, 1)) / self.cell_size).astype(int)
        upper = np.floor(positions[:, :, :2].max(axis=(0, 1)) / self.cell_size).astype(int)
        self.size = tuple(upper - self.lower + 1)
        self.buckets = defaultdict(list)
        for index, face in enumerate(positions):
            lower = self.cell(face[:, :2].min(axis=0))
            upper = self.cell(face[:, :2].max(axis=0))
            for row in range(lower[1], upper[1] + 1):
                for col in range(lower[0], upper[0] + 1):
                    self.buckets[col, row].append(index)
        self.planes = [plane_coefficients(face) for face in self.faces]

    def cell(self, position):
        return np.floor(np.asarray(position) / self.cell_size).astype(int) - self.lower

    def elevations(self, east, north):
        col, row = self.cell((east, north))
        for index in self.buckets[col, row]:
            x, y, z, ux, uy, vx, vy, uz, vz = self.planes[index]
            u = ux * (east - x) + uy * (north - y)
            v = vx * (east - x) + vy * (north - y)
            if u >= -1e-7 and v >= -1e-7 and u + v <= 1.0000001:
                yield z + u * uz + v * vz

    def modelica(self, destination):
        starts, indices = [1], []
        for row in range(self.size[1]):
            for col in range(self.size[0]):
                indices.extend(i + 1 for i in self.buckets[col, row])
                starts.append(len(indices) + 1)
        planes = ";\n    ".join(",".join(f"{value:.10f}" for value in row) for row in self.planes)
        max_faces = max(map(len, self.buckets.values()))
        starts_text = ",".join(map(str, starts))
        indices_text = ",".join(map(str, indices))
        west, south = self.lower * self.cell_size
        destination.write_text(f'''within RumPakCities.Worlds.Indianapolis;
package RoadDeckData "Wheel surfaces generated from Resources/Source/road-deck.json"
  constant Real west={west};
  constant Real south={south};
  constant Real spacing={self.cell_size};
  constant Integer columns={self.size[0]}, rows={self.size[1]}, maxFaces={max_faces};
  constant Integer starts[{len(starts)}]={{{starts_text}}};
  constant Integer indices[{len(indices)}]={{{indices_text}}};
  // Plane origin (east, north, up), inverse horizontal edge matrix, and the two vertical edges.
  constant Real planes[{len(self.planes)},9]=[
    {planes}];
end RoadDeckData;
''', encoding="utf-8")


class RoadDecks:
    def __init__(self, source, terrain, centerlines):
        authored = json.loads((source / "road-deck.json").read_text())
        self.roads = [RoadProfile(row, centerlines, terrain) for row in authored["decks"]]
        self.replaced_ids = {identifier for road in self.roads for identifier in road.ids}
        self.aerial_tile = tuple(authored["aerialTile"])
        self.aerial_path = source / authored["aerial"]["file"]
        self.terrain = terrain
        self.contact = DeckContact(
            face for road in self.roads for i in range(len(road.stations) - 1)
            for face in facets(road.strip(i, -road.width, road.width))
        )

    def build_mesh(self, lower_roads):
        scene = Scene()
        lower_index = STRtree(lower_roads)
        self.piers = []
        for road in self.roads:
            for i in range(len(road.stations) - 1):
                draw_span(scene, road, i)
                self.draw_fill(scene, lower_index, road, i)
            self.add_piers(scene, lower_index, road)
        self.faces = [(material, rows[i:i + 3])
                      for material, rows in scene.triangles.items() for i in range(0, len(rows), 3)]
        bounds = []
        for _, rows in self.faces:
            x, _, z = zip(*(vertex for vertex, _, _ in rows))
            bounds.append(box(min(x) - 1e-7, -max(z) - 1e-7, max(x) + 1e-7, -min(z) + 1e-7))
        self.mesh_index = STRtree(bounds)

    def draw_fill(self, scene, lower_index, road, station):
        north = road.points[station:station + 2, 1]
        if not any(start <= north[0] and north[1] <= end for start, end in road.fill_ranges):
            return
        side = 1 if road.reverse else -1
        edge = side * (road.width + .65)
        a, b = (road.edge(i, edge) for i in (station, station + 1))
        depth = max(a[2] - self.terrain.height(*a[:2]), b[2] - self.terrain.height(*b[:2]))
        if depth < .15:
            return
        foot = edge + side * min(10, 1.4 * depth)
        c, d = (road.edge(i, foot) for i in (station + 1, station))
        quad = (a, b, (*c[:2], self.terrain.height(*c[:2])), (*d[:2], self.terrain.height(*d[:2])))
        footprint = Polygon([row[:2] for row in quad])
        if not len(lower_index.query(footprint, predicate="intersects")):
            strip(scene, "Grass", quad if side > 0 else quad[::-1])

    def add_piers(self, scene, lower_index, road):
        for distance in np.arange(26, road.line.length - 20, 34):
            index = min(range(len(road.stations)), key=lambda i: abs(road.stations[i] - distance))
            east, north, top = road.edge(index, 0, -.75)
            ground = self.terrain.height(east, north)
            if top - ground < 2.25 or len(lower_index.query(Point(east, north).buffer(3), predicate="intersects")):
                continue
            scene.box("Concrete", east, north, ground - .1, 2.2, 2.2, top - ground + .16)
            self.piers.append([east, north, (top + ground) / 2, 1.1, 1.1, (top - ground) / 2, 0])

    def draw(self, scene, tile):
        for index in sorted(self.mesh_index.query(tile, predicate="intersects")):
            material, rows = self.faces[index]
            for vertices in clip_face(rows, tile.bounds):
                scene.triangle(material, [point[:3] for point in vertices], [point[3:] for point in vertices])

    def obstacles(self, tile):
        west, south, east, north = tile.bounds
        return [values for values in self.piers if west <= values[0] < east and south <= values[1] < north]

    def spawn_height(self, east, north):
        surfaces = list(self.contact.elevations(east, north))
        if not surfaces:
            raise ValueError(f"Deck spawn off the road at {east}, {north}")
        return max(surfaces)

    def aerial(self):
        pixels = np.asarray(Image.open(self.aerial_path).convert("RGB"), dtype=float)
        height, width = pixels.shape[:2]
        x, y = np.arange(width), np.arange(height)
        edge = np.minimum(np.minimum(x, width - 1 - x)[None, :],
                          np.minimum(y, height - 1 - y)[:, None])
        alpha = np.clip(edge / 32, 0, 1)[:, :, None]
        return Image.fromarray(np.round(pixels * alpha + np.array([112, 130, 105]) * (1 - alpha)).astype("uint8"))
