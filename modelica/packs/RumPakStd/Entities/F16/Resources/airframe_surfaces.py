"""Swept skin surfaces and fixed panel details for the F-16 exterior."""
from bisect import bisect_right
from math import cos, pi, sin, sqrt

import bmesh

from airframe_mesh import blend_sections, mesh, panel, rod


def foil(name, stations, finish, parent, side=1, vertical=False, joint=None):
    """Build a closed foil from span, leading edge, trailing edge, height and thickness."""
    steps = 24
    profile = [(1 - cos(pi * i / steps)) / 2 for i in range(steps + 1)]
    lower = profile[::-1] if joint == "wing" else profile[-2::-1] if joint == "rear" else profile[:0:-1]
    profile = [(t, 1) for t in profile] + [(t, -1) for t in lower]
    count = len(profile)
    spans = list(blend_sections(stations, subdivisions=3))
    points = []
    for width, leading, trailing, centre, thickness in spans:
        for chord, surface in profile:
            forward = leading + chord * (trailing - leading)
            # Thin rounded leading edge and a tapered, nearly sharp trailing edge.
            section = 5 * (0.2969 * sqrt(chord) - 0.1260 * chord - 0.3516 * chord**2
                           + 0.2843 * chord**3 - 0.1015 * chord**4)
            if joint == "wing":
                section = max(section, .26 if chord < .5 else .23)
            elif joint == "front":
                section = max(section, .36 * chord)
            elif joint == "rear":
                section = max(section, .36 * (1 - chord))
            z = centre + surface * thickness * section
            points.append((forward, z, side * width) if vertical else (forward, side * width, z))
    faces = [tuple(range(count)), tuple(range(len(points) - count, len(points)))]
    for station in range(len(spans) - 1):
        root = station * count
        for offset in range(count):
            i = root + offset
            j = root + (offset + 1) % count
            faces.append((i, j, j + count, i + count))
    surface = mesh(name, points, faces, finish, parent, smooth=True)
    normals = bmesh.new()
    try:
        normals.from_mesh(surface.data)
        bmesh.ops.recalc_face_normals(normals, faces=list(normals.faces))
        normals.to_mesh(surface.data)
    finally:
        normals.free()
    return surface


def wing(side, name, finish, body, links):
    # Cut one wing section at both Rig axes. A small overlap at the joints
    # keeps the hinge barrels covered through the full deflection range.
    def profile(width):
        center = .18 - .022 * (width - 1.15)
        leading = .22 - .82 * (width - 1.41)
        front = leading - .75
        rear = -2.88 - .17 * (width - 1.15)
        return center, leading, front, rear, .235 - .041 * (width - 1.15)

    fixed = [(.57, 4.7, -4.85, .20, .45), (.83, 3.61, -4.84, .195, .38),
             (1.03, 1.84, -4.72, .19, .30), (1.15, 1.13, -4.62, .18, .26)]
    for span in (1.16, 1.32, 1.41, 1.42, 1.56, 2.25, 3.1, 3.71, 3.72, 4.32, 4.86):
        z, leading, front, rear, thickness = profile(span)
        nose = {1.16: 1.09, 1.32: .46, 1.41: .22}.get(span, front + .045)
        aft = rear - .055 if span <= 3.71 else -3.78
        fixed.append((span, nose, aft, z, thickness))
    foil("Blended wing " + name, fixed, finish, body, side, joint="wing")
    forward, aft = [], []
    for span in (1.41, 2.25, 3.1, 3.71, 4.32, 4.86):
        z, leading, front, _, thickness = profile(span)
        forward.append((span, leading, front - .045, z, thickness * .64))
    for span in (1.154, 1.6, 2.25, 3.1, 3.716):
        z, _, _, rear, thickness = profile(span)
        aft.append((span, rear + .045, -3.78, z, thickness * .64))
    foil("Leading edge flap " + name, forward, finish, links["LeadingEdge" + name], side, joint="front")
    foil("Flaperon " + name, aft, finish, links["Flaperon" + name], side, joint="rear")
    foil("Stabilator " + name, [
        (.69, -4.67, -7.13, .126, .15), (1.15, -4.74, -7.29, .11, .14),
        (2.80, -6.21, -7.29, .033, .078), (2.91, -6.31, -7.19, .027, .055),
    ], finish, links["Stabilator" + name], side)


def tail(finish, body, links):
    foil("Vertical tail base fairing", [
        (.40,-1.90,-7.32,0,.49),(.73,-2.97,-7.42,0,.42),
        (1.12,-4.02,-7.26,0,.28),(1.29,-4.27,-6.23,0,.22),
    ],finish,body,vertical=True)
    # One straight swept hinge line for the fixed fin and the rudder.
    def hinge(z):
        return -5.39-(z-.75)*(.409/.912)
    stations = [(1.12,-4.12,-6.90,.24),(1.37,-4.39,-7.01,.23),
                (2.24,-5.33,-7.41,.19),(3.21,-6.38,-7.80,.135),
                (3.53,-6.72,-7.93,.115)]
    foil("Swept fixed fin",[(z,leading,hinge(z),0,thick) for z,leading,_,thick in stations],
         finish,body,vertical=True)
    foil("Rudder skin",[(z,hinge(z)-.013,trailing,0,thick*.60) for z,_,trailing,thick in stations],
         finish,links["Rudder"],vertical=True)
    panel("Vertical tail cap",[(-6.67,0,3.51),(-7.93,0,3.51),(-7.92,0,3.64),
                               (-6.74,0,3.64)],.068,finish,body,(0,1,0))
    for side in (-1,1):
        rod("Fin static wick",(-7.87,side*.03,3.59),(-8.04,side*.03,3.59),.006,finish,body,8)


def service_panels(stations, finish, parent):
    surface = list(blend_sections(stations))
    offsets = [station[0] for station in surface]

    def skin(x, angle):
        index = min(len(surface) - 2, bisect_right(offsets, x) - 1)
        left, right = surface[index:index + 2]
        t = (x - left[0]) / (right[0] - left[0])
        width, height, centre = [a + t * (b - a) for a, b in zip(left[1:], right[1:], strict=True)]
        return x, (width + 0.0025) * cos(angle), centre + (height + 0.0025) * sin(angle)

    points, faces = [], []
    for side in (1, -1):
        for xmin, xmax, low, high in [(3.85, 4.65, 0.23, 0.51), (-4.35, -3.68, 0.39, 0.67),
                                     (-5.58, -4.99, -0.31, -0.12)]:
            outline = [(xmin, low), (xmax, low), (xmax, high), (xmin, high)]
            for start, end in zip(outline, outline[1:] + outline[:1], strict=True):
                longitudinal = start[1] == end[1]
                first = len(points)
                for index in range(7):
                    t = index / 6
                    x, angle = (a + t * (b - a) for a, b in zip(start, end, strict=True))
                    angle = angle if side == 1 else pi - angle
                    for edge in (-1, 1):
                        points.append(skin(x + (0 if longitudinal else edge * 0.003),
                                           angle + (edge * 0.004 if longitudinal else 0)))
                faces.extend((i, i+1, i+3, i+2) for i in range(first, first + 12, 2))
    mesh("Flush service panel seams", points, faces, finish, parent)
