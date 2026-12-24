# SPDX-License-Identifier: Apache-2.0
"""Prepare a local Modelica binding from AGIBOT's A3 Ultra MJCF.

The generated binding contains vendor data and retains the upstream license.
Run with Python 3 and NumPy. The mesh files are separate from the plant binding.
"""

import argparse
import hashlib
import json
from pathlib import Path
import xml.etree.ElementTree as ET

import numpy as np


def vector(node, attribute, length, default=None):
    text = node.get(attribute)
    values = np.asarray(default if text is None else text.split(), dtype=float)
    if values.shape != (length,) or not np.isfinite(values).all():
        raise ValueError(f"Invalid {attribute} on {node.get('name', node.tag)}")
    return values


def rotation(node):
    if any(name in node.attrib for name in ("euler", "axisangle", "xyaxes", "zaxis")):
        raise ValueError("Expected a quaternion orientation")
    q = vector(node, "quat", 4, [1, 0, 0, 0])
    norm = np.linalg.norm(q)
    if norm == 0:
        raise ValueError("Zero orientation quaternion")
    w, x, y, z = q / norm
    return np.array([
        [1-2*(y*y+z*z), 2*(x*y-w*z), 2*(x*z+w*y)],
        [2*(x*y+w*z), 1-2*(x*x+z*z), 2*(y*z-w*x)],
        [2*(x*z-w*y), 2*(y*z+w*x), 1-2*(x*x+y*y)],
    ])


def spatial_inertia(body):
    node = body.find("inertial")
    if node is None:
        raise ValueError(f"Missing inertia on {body.get('name')}")
    mass = float(node.attrib["mass"])
    central = vector(node, "diaginertia", 3)
    if not np.isfinite(mass) or mass <= 0 or np.any(central <= 0):
        raise ValueError(f"Nonpositive mass or inertia on {body.get('name')}")
    x, y, z = vector(node, "pos", 3, [0, 0, 0])
    skew = np.array([[0, -z, y], [z, 0, -x], [-y, x, 0]])
    orientation = rotation(node)
    return np.block([
        [orientation @ np.diag(central) @ orientation.T + mass*skew@skew.T, mass*skew],
        [mass*skew.T, mass*np.eye(3)],
    ])


def read_tree(root):
    bodies, parents, hinges = [], [], []

    def visit(body, parent):
        ordinal = len(bodies)+1
        bodies.append(body)
        parents.append(parent)
        attached = body.findall("joint") + body.findall("freejoint")
        if len(attached) != 1:
            raise ValueError("Expected one joint per moving body")
        joint = attached[0]
        kind = "free" if joint.tag == "freejoint" else joint.get("type", "hinge")
        if kind != ("free" if parent == 0 else "hinge"):
            raise ValueError(f"Unsupported joint {joint.get('name')} of type {kind}")
        if parent != 0:
            if np.any(vector(joint, "pos", 3, [0, 0, 0]) != 0):
                raise ValueError("The hinge must be at the moving body's origin")
            hinges.append(joint)
        for child in body.findall("body"):
            visit(child, ordinal)

    visit(root, 0)
    return bodies, parents, hinges


def independent_coordinates(model, names):
    mappings = {}
    for entry in model.findall("equality/*"):
        if entry.tag != "joint" or entry.get("active", "true") != "true":
            raise ValueError("Only always-active affine joint couplings are supported")
        dependent, source = entry.get("joint1"), entry.get("joint2")
        offset, scale, *nonlinear = vector(entry, "polycoef", 5, [0, 1, 0, 0, 0])
        if dependent not in names or source not in names or dependent in mappings or any(nonlinear):
            raise ValueError(f"Unsupported joint coupling for {dependent}")
        mappings[dependent] = (source, scale, offset)
    independent = [name for name in names if name not in mappings]
    ids = {name: i+7 for i, name in enumerate(independent)}

    def resolve(name, visiting):
        if name in ids:
            return ids[name], 1.0, 0.0
        if name in visiting:
            raise ValueError(f"Cyclic joint coupling at {name}")
        source, scale, offset = mappings[name]
        coordinate, source_scale, source_offset = resolve(source, visiting | {name})
        return coordinate, scale*source_scale, offset+scale*source_offset

    coordinate, multiplier, offset = zip(*(resolve(name, set()) for name in names), strict=True)
    return independent, [*range(1, 7), *coordinate], [1.0]*6+list(multiplier), list(offset)


def reduced_pattern(parents, coordinates, size):
    coord_parent = [0, 1, 2, 3, 4, 5, *(parent+5 for parent in parents[1:])]
    rows = [set() for _ in range(size)]
    for full in range(1, len(coord_parent)+1):
        ancestor = full
        while ancestor > 0:
            first, second = sorted((coordinates[full-1], coordinates[ancestor-1]))
            rows[second-1].add(first)
            ancestor = coord_parent[ancestor-1]
    starts, columns, ordered = [1], [], []
    for i, row in enumerate(rows, 1):
        values = sorted(row)
        if not values or values[-1] != i or (
            len(values) > 1 and ordered[values[-2]-1] != values[:-1]
        ):
            raise ValueError("The coupled inertia does not have an ancestor-closed pattern")
        ordered.append(values)
        columns.extend(values)
        starts.append(len(columns)+1)
    return starts, columns


def sole_spheres(bodies):
    spheres = [
        (i, vector(g, "pos", 3, [0, 0, 0]), float(g.attrib["size"]))
        for i, body in enumerate(bodies, 1) for g in body.findall("geom")
        if g.get("type") == "sphere"
        and g.get("name", "").startswith(("left_foot", "right_foot"))
        and g.get("name", "").endswith("_collision")
    ]
    if not spheres or any(not np.isfinite(radius) or radius <= 0 for _, _, radius in spheres):
        raise ValueError("Expected positive sole collision spheres")
    return spheres


def inertia_projection(full_starts, full_columns, starts, columns, coordinates):
    slots = {
        (row, columns[k-1]): k
        for row, (start, end) in enumerate(zip(starts, starts[1:]), 1)
        for k in range(start, end)
    }
    targets, multiplicity = [], []
    for source, (start, end) in enumerate(zip(full_starts,full_starts[1:]), 1):
        for k in range(start,end):
            column = full_columns[k-1]
            lo, hi = sorted((coordinates[source-1], coordinates[column-1]))
            targets.append(slots[hi,lo])
            multiplicity.append(2.0 if source != column and lo == hi else 1.0)
    return targets, multiplicity


def geometry(model):
    roots = model.findall("worldbody/body")
    if len(roots) != 1 or model.find("compiler").get("angle", "degree") != "radian":
        raise ValueError("Expected one radian-based floating tree")
    bodies, parents, hinges = read_tree(roots[0])
    names = [joint.attrib["name"] for joint in hinges]
    if len(set(names)) != len(names):
        raise ValueError("Duplicate hinge names")
    independent, coord, scale, angle_offset = independent_coordinates(model, names)
    initial = vector(model.find("keyframe/key"), "qpos", 7+len(names))
    start, column = reduced_pattern(parents, coord, 6+len(independent))
    full_dofs = 6+len(names)
    full_start, full_column = reduced_pattern(parents, list(range(1,full_dofs+1)), full_dofs)
    targets, multiplicity = inertia_projection(full_start,full_column,start,column,coord)
    spheres = sole_spheres(bodies)
    joint_range = [[-np.inf, np.inf] for _ in independent]
    for i, joint in enumerate(hinges):
        if "range" not in joint.attrib or joint.get("limited") == "false":
            continue
        low, high = vector(joint, "range", 2)
        if scale[i+6] == 0:
            if not low <= angle_offset[i] <= high:
                raise ValueError(f"Fixed mimic angle violates range on {joint.get('name')}")
            continue
        low, high = sorted((value-angle_offset[i])/scale[i+6] for value in (low, high))
        bound = joint_range[coord[i+6]-7]
        bound[0], bound[1] = max(bound[0], low), min(bound[1], high)
        if bound[0] >= bound[1]:
            raise ValueError(f"Incompatible hinge ranges on {joint.get('name')}")
    return dict(
        bodies=len(bodies), joints=len(independent), physicalEntries=len(full_column),
        entries=len(column), spheres=len(spheres),
        parent=parents, offset=[vector(body, "pos", 3, [0,0,0]) for body in bodies[1:]],
        mount=[rotation(body) for body in bodies[1:]],
        axis=[vector(joint, "axis", 3, [0,0,1]) for joint in hinges],
        inertia=[spatial_inertia(body) for body in bodies],
        armature=[float(joint.get("armature", "0")) for joint in hinges],
        damping=[float(joint.get("damping", "0")) for joint in hinges],
        coordinate=coord, multiplier=scale, angleOffset=angle_offset,
        rowStart=start, column=column, targetSlot=targets, multiplicity=multiplicity,
        initialPosition=[*initial[:7], *(initial[7+names.index(name)] for name in independent)],
        jointRange=[bounds if np.isfinite(bounds).all() else [0, 0] for bounds in joint_range],
        sphereBody=[i for i, _, _ in spheres], sphereCentre=[c for _, c, _ in spheres],
        sphereRadius=[r for _, _, r in spheres],
    )


def literal(value):
    if isinstance(value, (list, tuple, np.ndarray)):
        return "{" + ",".join(map(literal, value)) + "}"
    if isinstance(value, (float, np.floating)) and not np.isfinite(value):
        raise ValueError("Nonfinite parameter")
    return str(value)


OPTICAL_MOUNTS = {
    "ultra_head_stereo_camera_Link": ("head-stereo", "stereo"),
    "ultra_head_fisheye_camera_left_Link": ("head-fisheye-left", "fisheye"),
    "ultra_head_fisheye_camera_right_Link": ("head-fisheye-right", "fisheye"),
    "ultra_head_fisheye_camera_back_Link": ("head-fisheye-rear", "fisheye"),
    "D457_in_torso_Link": ("chest-d457", "rgbd"),
    "D415_in_torso_Link": ("waist-d415", "rgbd"),
    "left_hand_camera_Link": ("left-wrist-d405", "rgbd"),
    "right_hand_camera_Link": ("right-wrist-d405", "rgbd"),
    "senyun_in_torso_Link": ("torso-fisheye", "fisheye"),
    "ultra_head_mid360_Link": ("neck-mid360", "lidar"),
}


def sensor_mounts(bodies):
    def mount(element, body, name, kind):
        quat = vector(element, "quat", 4, [1,0,0,0])
        norm = np.linalg.norm(quat)
        if norm == 0:
            raise ValueError(f"Zero sensor orientation: {name}")
        return dict(id=name, kind=kind, body=body, position=vector(element,"pos",3,[0,0,0]).tolist(),
                    quaternion=(quat/norm).tolist())

    sites = {site.attrib["name"]: (i, site) for i, body in enumerate(bodies, 1)
             for site in body.findall("site") if "name" in site.attrib}
    imus = [mount(site, i, name, "imu") for name in ("imu_in_pelvis", "imu_in_torso")
            if name in sites for i, site in [sites[name]]]
    optics = [mount(geom, i, *OPTICAL_MOUNTS[geom.attrib["mesh"]])
              for i, body in enumerate(bodies, 1) for geom in body.findall("geom")
              if geom.get("class") == "visual" and geom.get("mesh") in OPTICAL_MOUNTS]
    return imus, optics


def visual_manifest(model, digest, sensors):
    bodies, parents, hinges = read_tree(model.find("worldbody/body"))
    meshes = {mesh.attrib["name"]: mesh for mesh in model.findall("asset/mesh")}
    visuals = []
    for i, body in enumerate(bodies, 1):
        for geom in body.findall("geom"):
            if geom.get("class") != "visual":
                continue
            mesh = meshes[geom.attrib["mesh"]]
            name = mesh.attrib["file"]
            if Path(name).name != name or any(k in mesh.attrib for k in ("refpos","refquat")):
                raise ValueError(f"Unsupported mesh frame or path: {name}")
            quat = vector(geom, "quat", 4, [1,0,0,0])
            norm = np.linalg.norm(quat)
            if norm == 0:
                raise ValueError(f"Zero mesh orientation: {name}")
            visuals.append(dict(
                body=i, mesh=f"meshes/{name}",
                position=vector(geom,"pos",3,[0,0,0]).tolist(),
                quaternion=(quat/norm).tolist(),
                scale=vector(mesh,"scale",3,[1,1,1]).tolist(),
                color=vector(geom,"rgba",4,[0.5,0.5,0.5,1]).tolist(),
            ))
    views = [dict(id="agibot", label="AgiBot orbit", kind="orbit", body=1, position=[0, 0, -0.12])]
    for part in visuals:
        if part["mesh"].endswith("/ultra_head_stereo_camera_Link.STL"):
            w, x, y, z = part["quaternion"]
            forward = np.array([1-2*(y*y+z*z), 2*(x*y+w*z), 2*(x*z-w*y)])
            views.append(dict(id="agibot-fpv", label="AgiBot FPV", kind="mounted", body=part["body"],
                              position=(np.asarray(part["position"]) + 0.045*forward).tolist(),
                              quaternion=part["quaternion"], fieldOfView=72))
            break
    commands = [dict(id=command, label=label, intent=intent) for command, label, intent in [
        ("forward", "Walk forward", "forward"), ("backward", "Walk backward", "backward"),
        ("left", "Turn left", "turnLeft"), ("right", "Turn right", "turnRight"),
    ]]
    return dict(
        mjcfSha256=digest,
        license="MulanPSL-2.0",
        bodyNames=[body.attrib["name"] for body in bodies],
        visuals=visuals,
        sensors=sensors,
        interaction=dict(views=views, commands=commands),
        physics=dict(
            spatialInertia=np.array([spatial_inertia(body) for body in bodies]).ravel().tolist(),
            links=[dict(parent=parent, center=vector(body.find("inertial"), "pos", 3, [0, 0, 0]).tolist(),
                        joint=None if parent == 0 else dict(
                            name=hinges[i-1].attrib["name"],
                            axis=vector(hinges[i-1], "axis", 3, [0, 0, 1]).tolist()))
                   for i, (body, parent) in enumerate(zip(bodies, parents))],
            spheres=[dict(body=i, center=center.tolist(), radius=radius)
                     for i, center, radius in sole_spheres(bodies)],
        ),
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("mjcf", type=Path)
    parser.add_argument("output", type=Path, help="Output file named AgibotA3UltraP1.mo")
    parser.add_argument("--visual-manifest", type=Path, help="Optional mesh-to-link pose mapping")
    args = parser.parse_args()
    content = args.mjcf.read_bytes()
    model = ET.fromstring(content)
    values = geometry(model)
    bodies, _, _ = read_tree(model.find("worldbody/body"))
    imus, optics = sensor_mounts(bodies)
    for prefix, mounts in [("imu", imus), ("optical", optics)]:
        if mounts:
            values.update({prefix+"Count":len(mounts), prefix+"Body":[entry["body"] for entry in mounts],
                           prefix+"Offset":[entry["position"] for entry in mounts],
                           prefix+"Quaternion":[entry["quaternion"] for entry in mounts]})
    bindings = ",\n      ".join(f"{key}={literal(value)}" for key, value in values.items())
    digest = hashlib.sha256(content).hexdigest()
    source = "RumPakStd.Entities.AgibotA3Ultra"
    args.output.write_text(f"""// Data converted from AGIBOT's MJCF under MulanPSL-2.0.
// SHA-256 of the source MJCF: {digest}
within;
package AgibotA3UltraP1
  record Data
    extends {source}.Geometry(
      {bindings});
  end Data;
  model Plant
    extends {source}.Plant(rig=Data());
  end Plant;
  model System
    extends {source}.System(rig=Data());
  end System;
  model InstrumentedSystem
    extends {source}.InstrumentedSystem(rig=Data());
  end InstrumentedSystem;
  model Dock
    extends {source}.Dock(rig=Data());
  end Dock;
end AgibotA3UltraP1;
""")
    if args.visual_manifest:
        manifest = visual_manifest(model,digest,imus+optics)
        args.visual_manifest.write_text(json.dumps(manifest,indent=2)+"\n")


if __name__ == "__main__":
    main()
