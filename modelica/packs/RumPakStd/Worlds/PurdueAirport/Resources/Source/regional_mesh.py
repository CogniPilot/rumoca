"""Bake the regional buildings and trees into independently streamable GLBs."""
from array import array
from collections import defaultdict
import gzip
import json
from math import atan2, cos, hypot, pi, sin
from pathlib import Path
from tempfile import TemporaryDirectory
from zlib import crc32

import bpy
from mathutils import Vector
from mathutils.geometry import tessellate_polygon

from local_grid import REGION
from mesh import MeshBatch, material
from scenery import canopy

SOURCE = Path(__file__).resolve().parent
SPAN = 3000
WALLS = [(0.52, 0.44, 0.33), (0.39, 0.20, 0.135), (0.63, 0.60, 0.52), (0.37, 0.41, 0.45)]
ROOFS = [(0.24, 0.20, 0.17), (0.33, 0.32, 0.31), (0.26, 0.28, 0.31), (0.44, 0.39, 0.32)]
FOLIAGE = [(0.10, 0.18, 0.059), (0.072, 0.134, 0.045), (0.132, 0.20, 0.064), (0.067, 0.116, 0.052)]


def deck(points, height):
    return [(x,y,height) for x,y in points]


def walls(batch, ring, ground, eaves):
    count = len(ring)
    batch.append([*deck(ring,ground),*deck(ring,eaves)],
                 [(i,(i+1)%count,(i+1)%count+count,i+count) for i in range(count)])


def flat_roof(batch,rings,eaves):
    loops = [[Vector((x,y,eaves)) for x,y in ring] for ring in rings]
    if len(rings) == 1:
        batch.append(loops[0],[tuple(range(len(loops[0])))])
        return
    vertices = [point for loop in loops for point in loop]
    for triangle in tessellate_polygon(loops):
        points = [vertices[index] for index in triangle] if isinstance(triangle[0],int) else triangle
        batch.append(points,[(0,1,2)])


def gable(batch,ring,eaves,rise):
    first = hypot(ring[1][0]-ring[0][0],ring[1][1]-ring[0][1])
    second = hypot(ring[2][0]-ring[1][0],ring[2][1]-ring[1][1])
    offset = int(first > second)
    points = ring[offset:]+ring[:offset]
    ridge = [((a[0]+b[0])/2,(a[1]+b[1])/2,eaves+rise)
             for a,b in ((points[0],points[1]),(points[2],points[3]))]
    batch.append([*deck(points,eaves),*ridge],[(0,1,4),(2,3,5),(1,2,5,4),(3,0,4,5)])


def windows(batch,ring,base,eaves,kind):
    if kind in {"shed","garage","garages","barn","greenhouse","carport"} or eaves-base < 3.5:
        return
    floors = min(30,max(1,round((eaves-base)/3.25)))
    for a,b in zip(ring,ring[1:]+ring[:1]):
        dx,dy = b[0]-a[0],b[1]-a[1]
        length = hypot(dx,dy)
        if length < 4:
            continue
        columns = min(16,max(1,int(length/4.1)))
        offset = (dy/length*.075,-dx/length*.075)
        aperture = (0.49 if floors<3 else 0.65)/columns
        for floor in range(floors):
            z = base+(floor+.36)*(eaves-base)/floors
            for column in range(columns):
                start = (column+.5)/columns-aperture*.5
                finish = start+aperture
                x,y = a[0]+offset[0],a[1]+offset[1]
                batch.append([(x+t*dx,y+t*dy,z+h) for t,h in
                              ((start,0),(finish,0),(finish,1.18),(start,1.18))],[(0,1,2,3)])


def building_levels(ground, outline):
    levels = [ground.level(x,y) for x,y in outline]
    return min(levels)-.18, max(levels)


def obstacle(ground, entry):
    """Oriented box in the same ENU frame and vertical range as the baked building."""
    outline = entry[-1][0]
    foundation, base = building_levels(ground, outline)
    top = base+entry[2]
    def fit(a, b):
        angle = atan2(b[1]-a[1],b[0]-a[0])
        c,s = cos(angle),sin(angle)
        xs,ys = zip(*((x*c+y*s,y*c-x*s) for x,y in outline))
        x,y = (min(xs)+max(xs))/2,(min(ys)+max(ys))/2
        return [x*c-y*s,x*s+y*c,(foundation+top)/2,max(xs)-x,max(ys)-y,(top-foundation)/2,angle]
    candidates = (fit(outline[i-1],point) for i,point in enumerate(outline))
    box = min(candidates,key=lambda row:row[3]*row[4])
    return [round(value,5 if i==6 else 3) for i,value in enumerate(box)]


def building(batches, entry, ground, detailed):
    identity, kind, height, roof_shape, roof_height, rings = entry
    outline = rings[0]
    hue = crc32(identity.encode())
    foundation,base = building_levels(ground,outline)
    xs,ys = zip(*outline)
    residential = kind in {"house","detached","terrace","residential","bungalow","yes"}
    good_rectangle = len(rings)==1 and len(outline)==4 and min(max(xs)-min(xs),max(ys)-min(ys))>=3.2
    pitched = good_rectangle and (roof_shape in {"gabled","saltbox"} or
                                  roof_shape is None and residential and height<11 and hue%4!=0)
    rise = min(height*.44,roof_height or height*.31,3.8) if pitched else 0
    eaves = base+height-rise
    wall = batches["wall"][((hue >> 8) % 3) if residential else (hue >> 8) % 4]
    roof = batches["roof"][hue % 4]
    for ring in rings:
        walls(wall,ring,foundation,eaves)
    if pitched:
        gable(roof,outline,eaves,rise)
    else:
        flat_roof(roof,rings,eaves)
    if detailed:
        windows(batches["glass"][0],outline,base,eaves,kind)


def distant_tree(batch,x,y,base,height,radius,twist):
    points = [(x+radius*cos(i*pi/2+twist),y+radius*sin(i*pi/2+twist),base+height*.56)
              for i in range(4)]
    batch.append([*points,(x,y,base+height),(x,y,base+height*.23)],
                 [(i,(i+1)%4,4) for i in range(4)]+[((i+1)%4,i,5) for i in range(4)])


def add_trees(batches, trees, ground, detailed):
    for i,(x,y,height,scale,color) in enumerate(trees):
        radius = max(1.2,min(6.2,height*.33))*scale
        level = ground.level(x,y)
        if detailed:
            canopy(batches["tree"][color],x,y,level,height,radius,i*.85)
            trunk = batches["trunk"][0]
            stem = min(.38,height*.017)
            walls(trunk,[(x-stem,y-stem),(x+stem,y-stem),(x+stem,y+stem),(x-stem,y+stem)],
                  level,level+height*.5)
        elif i % 2 == 0:
            distant_tree(batches["tree"][color],x,y,level,height,radius*1.18,i*.85)


def export_palette(name, groups, colors, smooth=False):
    """One draw per surface type, retaining linear palette colors on vertices."""
    finish = material(name, (1, 1, 1), .82)
    shader = finish.node_tree.nodes.get("Principled BSDF")
    tint = finish.node_tree.nodes.new("ShaderNodeVertexColor")
    tint.layer_name = "Color"
    finish.node_tree.links.new(tint.outputs["Color"], shader.inputs["Base Color"])
    merged = MeshBatch(name, finish, smooth=smooth)
    values = array("f")
    for kind in groups:
        for batch, color in zip(groups[kind], colors[kind], strict=True):
            values.extend(array("f", [*color, 1]) * len(batch.vertices))
            merged.append(batch.vertices, batch.faces)
    merged.export(values)


def export(path,ground,buildings,trees,near):
    colors = {"wall":WALLS,"roof":ROOFS,"tree":FOLIAGE,"glass":[(.057,.082,.10)],"trunk":[(.14,.11,.078)]}
    groups = {name:[MeshBatch(name, None) for _ in palette] for name,palette in colors.items()}
    groups["glass"][0] = MeshBatch("glass-0", material("glass-0", colors["glass"][0], .34))
    for entry in buildings:
        building(groups,entry,ground,near)
    add_trees(groups,trees,ground,near)
    export_palette("wall-solid", {k:groups[k] for k in ("wall","roof","trunk")}, colors)
    export_palette("tree-crown", {"tree":groups["tree"]}, colors, smooth=near)
    groups["glass"][0].export()
    with TemporaryDirectory() as temporary:
        unpacked = Path(temporary) / path.name
        bpy.ops.export_scene.gltf(filepath=str(unpacked),export_format="GLB",export_yup=True)
        path.with_suffix(".glb.gz").write_bytes(gzip.compress(unpacked.read_bytes(),compresslevel=6,mtime=0))
    bpy.ops.object.select_all(action="SELECT")
    bpy.ops.object.delete(use_global=False)
    for datablocks in (bpy.data.meshes,bpy.data.materials):
        for entry in list(datablocks):
            if entry.users==0:
                datablocks.remove(entry)


def tile_key(east,north):
    west,south,_,_ = REGION
    return int((east-west)//SPAN),int((north-south)//SPAN)


def region(output,ground, *, geometry=True):
    snapshot = json.loads(gzip.decompress((SOURCE/"openstreetmap-buildings.json.gz").read_bytes()))
    canopy = json.loads(gzip.decompress((SOURCE/"regional-canopy.json.gz").read_bytes()))
    buildings,trees = defaultdict(list),defaultdict(list)
    for entry in snapshot["buildings"]:
        outline = entry[-1][0]
        buildings[tile_key(*(sum(ax)/len(outline) for ax in zip(*outline)))].append(entry)
    for tree in [*snapshot["trees"],*canopy]:
        trees[tile_key(*tree[:2])].append(tree)
    tiles = []
    for i,j in sorted(buildings.keys() | trees.keys()):
        west,south = REGION[0]+i*SPAN,REGION[1]+j*SPAN
        name = f"lafayette-{i}-{j}"
        sources = {level:f"{name}-{level}.glb" for level in ("near","far")}
        if geometry:
            for level,filename in sources.items():
                export(output/filename,ground,buildings[i,j],trees[i,j],level=="near")
        boxes = [obstacle(ground,entry) for entry in buildings[i,j]]
        tiles.append({"id":name,"minX":west,"maxX":min(west+SPAN,REGION[2]),
                      "minZ":-min(south+SPAN,REGION[3]),"maxZ":-south,"obstacles":boxes,**sources})
    (output/"lafayette-tiles.json").write_text(json.dumps({
        "waterTriangles":json.loads(gzip.decompress((SOURCE/"openstreetmap-water.json.gz").read_bytes()))["triangles"],
        "tiles":tiles,"streaming":{"near":520,"far":4500,"height":120,"frustum":True}},
        separators=(",",":"))+"\n")
