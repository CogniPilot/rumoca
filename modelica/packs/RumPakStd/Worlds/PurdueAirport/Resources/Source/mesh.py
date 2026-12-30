"""Small glTF-bake mesh batches in airport-local east, north and up metres."""
from bisect import bisect_right
from itertools import product
from math import cos, hypot, sin, sqrt
from pathlib import Path
import re

import bpy

from local_grid import DATUM, FEET, SPACING, region_axis

WORLD = Path(__file__).resolve().parents[2]


def matrix(package, name):
    body = (WORLD / (package + ".mo")).read_text()
    raw = re.search(rf"{name}\[[^\]]+\]=\[(.*?)\]", body, re.S)[1]
    return [tuple(float(value) for value in row.split(",")) for row in raw.split(";")]


def material(name, color, roughness=0.78, photo=None):
    finish = bpy.data.materials.new(name)
    finish.diffuse_color = (*color, 1)
    finish.use_nodes = True
    nodes = finish.node_tree.nodes
    shader = nodes.get("Principled BSDF")
    shader.inputs["Base Color"].default_value = finish.diffuse_color
    shader.inputs["Roughness"].default_value = roughness
    if photo is not None:
        texture = nodes.new("ShaderNodeTexImage")
        texture.image = bpy.data.images.load(str(photo))
        tint = nodes.new("ShaderNodeMix")
        tint.data_type = "RGBA"
        tint.blend_type = "MULTIPLY"
        tint.inputs[0].default_value = 1
        tint.inputs[7].default_value = finish.diffuse_color
        finish.node_tree.links.new(texture.outputs["Color"], tint.inputs[6])
        finish.node_tree.links.new(tint.outputs[2], shader.inputs["Base Color"])
    return finish


class MeshBatch:
    def __init__(self, name, finish, texture_bounds=None, smooth=False):
        self.name = name
        self.finish = finish
        self.bounds = texture_bounds
        self.smooth = smooth
        self.vertices = []
        self.faces = []

    def append(self, points, faces):
        shift = len(self.vertices)
        self.vertices.extend(points)
        self.faces.extend(tuple(shift + i for i in face) for face in faces)

    def export(self, colors=None):
        if not self.vertices:
            return
        mesh = bpy.data.meshes.new(self.name)
        mesh.from_pydata(self.vertices, [], self.faces)
        mesh.update()
        mesh.materials.append(self.finish)
        if colors is not None:
            tint = mesh.color_attributes.new(name="Color", type="FLOAT_COLOR", domain="POINT")
            tint.data.foreach_set("color", colors)
            mesh.color_attributes.active_color = tint
        for face in mesh.polygons:
            face.use_smooth = self.smooth
        obj = bpy.data.objects.new(self.name, mesh)
        bpy.context.collection.objects.link(obj)
        if self.bounds:
            west, south, east, north = self.bounds
            texcoords = mesh.uv_layers.new()
            for loop in mesh.loops:
                x, y, _ = mesh.vertices[loop.vertex_index].co
                texcoords.data[loop.index].uv = ((x - west) / (east - west), (y - south) / (north - south))


def frame(east, north, heading, local_x, local_y, up):
    c, s = cos(heading), sin(heading)
    return (east + local_x * c - local_y * s, north + local_x * s + local_y * c, up)


def cuboid(batch, row):
    east, north, up, hx, hy, hz, heading = row
    points = [frame(east, north, heading, x * hx, y * hy, up + z * hz)
              for z in [-1, 1] for x, y in [(-1, -1), (1, -1), (1, 1), (-1, 1)]]
    batch.append(points, [(3, 2, 1, 0), (4, 5, 6, 7), (0, 1, 5, 4),
                         (1, 2, 6, 5), (2, 3, 7, 6), (3, 0, 4, 7)])


def cell_index(axis, value):
    return min(len(axis) - 2, max(0, bisect_right(axis, value) - 1))


def cell_fraction(axis, index, value):
    return max(0, min(1, (value - axis[index]) / (axis[index + 1] - axis[index])))


def grade_runways(grid, eastings, northings):
    """Apply Terrain.gradeRunways to the survey for standalone Blender exports."""
    first, second = runways = matrix("Layout", "runways")
    (end10, end28), (end05, end23) = matrix("Terrain", "runwayEnds")
    length = first[3]
    base = end10 * FEET - DATUM
    slope = (end28 - end10) * FEET / length

    def station(x, y, axis):
        e, n, angle, _, _ = axis
        along = (x-e)*cos(angle) + (y-n)*sin(angle)
        across = (y-n)*cos(angle) - (x-e)*sin(angle)
        return along, across

    # A linear grade on 10/28 and a quadratic across it let both runway
    # centrelines pass through the same point with no step at the intersection.
    def cross_slope(distance, elevation):
        a, b, angle, _, _ = second
        u, v = station(a+distance*cos(angle), b+distance*sin(angle), first)
        return v, (elevation*FEET - DATUM - base - slope*u) / v

    v0, g0 = cross_slope(0, end05)
    v1, g1 = cross_slope(second[3], end23)
    curvature = (g1-g0)/(v1-v0)
    for y, row in zip(northings, grid, strict=True):
        for i, x in enumerate(eastings):
            gap = float("inf")
            for axis in runways:
                u, v = station(x, y, axis)
                gap = min(gap, hypot(max(-u, u-axis[3], 0), max(abs(v)-axis[4]/2, 0)))
            # Include every vertex of every intersected ground triangle, then
            # blend into the sampled terrain over the next grid interval.
            t = min(1, max(0, gap / SPACING - sqrt(2)))
            u, v = station(x, y, first)
            paved = base + slope*u + v*(g0 + curvature*(v-v0))
            row[i] = round(paved + (row[i]-paved)*t*t*(3-2*t), 2)


class Ground:
    def __init__(self):
        self.grid = [list(row) for row in matrix("TerrainData", "height")]
        self.eastings, self.northings = region_axis(0), region_axis(1)
        self.columns, self.rows = len(self.eastings), len(self.northings)
        if len(self.grid) != self.rows or any(len(row) != self.columns for row in self.grid):
            raise ValueError("The Modelica terrain grid does not match the scenery coordinates")
        grade_runways(self.grid, self.eastings, self.northings)

    def buildings(self):
        for x, y, _, a, b, c, yaw in matrix("Layout", "buildings"):
            yield x, y, round(self.level(x, y) + c, 5), a, b, c, yaw

    def cell(self, east, north):
        return cell_index(self.eastings, east), cell_index(self.northings, north)

    def level(self, east, north):
        i, j = self.cell(east, north)
        u = cell_fraction(self.eastings, i, east)
        v = cell_fraction(self.northings, j, north)
        a, b = self.grid[j][i:i + 2]
        c, d = self.grid[j + 1][i:i + 2]
        return a + u * (b - a) + v * (c - a) if u + v <= 1 else d + (1 - u) * (c - d) + (1 - v) * (b - d)

    def corners(self, i, j):
        return [(self.eastings[i + a], self.northings[j + b],
                 self.grid[j + b][i + a]) for a, b in [(0, 0), (1, 0), (0, 1), (1, 1)]]

    def paint(self, batch, polygon, lift):
        xs, ys = zip(*polygon)
        lo_i, lo_j = self.cell(min(xs), min(ys))
        hi_i, hi_j = self.cell(max(xs), max(ys))
        for i, j in product(range(lo_i, hi_i + 1), range(lo_j, hi_j + 1)):
            corners = self.corners(i, j)
            for indices in [(0, 1, 2), (3, 2, 1)]:
                triangle = [corners[k][:2] for k in indices]
                points = clip_polygon(polygon, triangle)
                if len(points) >= 3:
                    xyz = [(x, y, self.level(x, y) + lift) for x, y in points]
                    batch.append(xyz, [tuple(range(len(points)))])


def clip_polygon(subject, triangle):
    for a, b in zip(triangle, triangle[1:] + triangle[:1]):
        if not subject:
            break
        dx, dy = b[0] - a[0], b[1] - a[1]
        vertices = subject
        subject = []
        inferior = vertices[-1]
        previous = dx * (inferior[1] - a[1]) - dy * (inferior[0] - a[0])
        for point in vertices:
            current = dx * (point[1] - a[1]) - dy * (point[0] - a[0])
            if (current >= 0) != (previous >= 0):
                fraction = previous / (previous - current)
                subject.append(tuple(p + fraction * (q - p) for p, q in zip(inferior, point)))
            if current >= 0:
                subject.append(point)
            inferior, previous = point, current
    return subject
