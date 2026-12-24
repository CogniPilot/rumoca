"""Bake the georeferenced Indianapolis terrain, road surfaces and building tiles."""

import argparse
import gzip
import json
import math
from pathlib import Path

import numpy as np
from PIL import Image
from shapely import STRtree, constrained_delaunay_triangles, make_valid, union_all
from shapely.geometry import LineString, Point, Polygon, box

from buildings import HOUSE_STYLES, WINDOW, load_city_window, place_house, place_windows, residential_prototypes, variation
from gltf import Scene, write
from hydrography import draw_bank, load_water
from road_deck import RoadDecks
from materials import FACADE, STREET_LEVEL, SURFACE_SPANS, material_library
from vegetation import model_tree

ORIGIN = (572265, 4402241, 215)
WIDTHS = dict(A=6.7, B=7.1, C=5.6, D=4.3, E=2.4, F=2)
CELLS_PER_TILE = 8


def polygons(geometry):
    if geometry.geom_type == "Polygon":
        if geometry.area > 0.035:
            yield geometry
    elif hasattr(geometry, "geoms"):
        for item in geometry.geoms:
            yield from polygons(item)


class Terrain:
    def __init__(self, source):
        meta = json.loads(source.joinpath("terrain.json").read_text())
        image = np.asarray(Image.open(source / "terrain.tif"))
        if not np.isfinite(image).all() or np.min(image) < 100:
            raise ValueError("Invalid 3DEP elevation raster")
        self.heights = np.round(np.flipud(image) - ORIGIN[2], 3)
        self.west = meta["west"] - ORIGIN[0]
        self.south = meta["south"] - ORIGIN[1]
        self.step = meta["spacing"]
        self.col_start, self.row_start = meta["tileOrigin"]
        self.rows, self.columns = self.heights.shape
        if any((count - 1) % CELLS_PER_TILE for count in self.heights.shape):
            raise ValueError("The terrain must contain an integral number of tiles")
        self.col_stop = self.col_start + (self.columns - 1) // CELLS_PER_TILE
        self.row_stop = self.row_start + (self.rows - 1) // CELLS_PER_TILE
        xs = [self.west + i * self.step for i in range(self.columns)]
        ys = [self.south + i * self.step for i in range(self.rows)]
        self.extent = box(xs[0], ys[0], xs[-1], ys[-1])
        triangles = []
        for south, north in zip(ys, ys[1:]):
            for west, east in zip(xs, xs[1:]):
                triangles.extend([
                    Polygon([(west, south), (east, south), (west, north)]),
                    Polygon([(east, south), (east, north), (west, north)]),
                ])
        self.triangle_index = STRtree(triangles)

    def height(self, x, y):
        u = min(self.columns-1,max(0,(x-self.west)/self.step))
        v = min(self.rows-1,max(0,(y-self.south)/self.step))
        i, j = min(int(u),self.columns-2), min(int(v),self.rows-2)
        u,v = u-i,v-j
        a,b = self.heights[j,i:i+2]
        c,d = self.heights[j+1,i:i+2]
        return float(a+u*(b-a)+v*(c-a) if u+v<=1 else d+(1-u)*(c-d)+(1-v)*(b-d))

    def modelica(self, output):
        table = ";\n    ".join(",".join(f"{h:.3f}" for h in row) for row in self.heights)
        output.write_text(f'''within RumPakCities.Worlds.Indianapolis;
package TerrainData "Baked USGS 3DEP elevation samples. Regenerate with Resources/Source/bake.py"
  constant Integer rows={self.rows};
  constant Integer columns={self.columns};
  constant Real west={self.west:.9f};
  constant Real south={self.south:.9f};
  constant Real spacing={self.step:.9f};
  constant Real height[rows,columns]=[
    {table}];
end TerrainData;
''')

    def tile(self, col, row):
        col -= self.col_start
        row -= self.row_start
        span = CELLS_PER_TILE * self.step
        return box(self.west + col * span, self.south + row * span,
                   self.west + (col + 1) * span, self.south + (row + 1) * span)



def read(source, name):
    with gzip.open(source / (name+".json.gz"), "rt", encoding="utf-8") as file:
        return json.load(file)


def local(p):
    return p[0]-ORIGIN[0],p[1]-ORIGIN[1]


def roads(source):
    lines, classes, identifiers = [], [], []
    for feature in read(source,"roads"):
        tags = feature["attributes"]
        if tags["OPER_STATUS"] != "BUILT":
            continue
        for points in feature["geometry"]["paths"]:
            line=LineString([local(p) for p in points]) if len(points)>1 else None
            if line is not None and line.length>2:
                lines.append(line.simplify(.32))
                classes.append(tags["STRCLASS"])
                identifiers.append(tags["OBJECTID"])
    return lines, classes, identifiers


def height_classification(shape, identifier):
    e,n=shape.centroid.coords[0]
    area=shape.area
    variation=(identifier*1357 % 337)/336
    near_core=math.hypot(e+145,n-110)<650
    if area<245 and not near_core:
        return 3.2+2.7*variation, ("House siding" if identifier%3 else "House brick")
    if near_core and area>950 and identifier%6==0:
        return 32+61*variation,"Glass tower"
    if near_core or 210<area<850:
        return 7+variation*(23 if near_core else 9), ("Loft" if identifier%2 else "Office")
    return 5+8*variation,"Warehouse"


def footprints(source):
    entries=[]
    for feature in read(source,"buildings"):
        rings=feature["geometry"]["rings"]
        solid=None
        for ring in rings:
            polygon=make_valid(Polygon([local(p) for p in ring]))
            solid=polygon if solid is None else solid.symmetric_difference(polygon)
        if solid is None:
            continue
        for outline in polygons(solid.simplify(.6,preserve_topology=True)):
            if outline.area>18:
                identifier = feature["attributes"]["OBJECTID"]
                entries.append((outline, *height_classification(outline, identifier), identifier))
    return entries


def draw_surface(scene, terrain, geometry, material, rise, uv, elevation=None):
    height = elevation or terrain.height
    for index in terrain.triangle_index.query(geometry, predicate="intersects"):
        clipped = geometry.intersection(terrain.triangle_index.geometries[index])
        for outline in polygons(clipped):
            for triangle in constrained_delaunay_triangles(outline).geoms:
                points = list(triangle.exterior.coords)[:3]
                if not triangle.exterior.is_ccw:
                    points.reverse()
                scene.triangle(
                    material, [(x, height(x, y) + rise, -y) for x, y in points],
                    [uv(x, y) for x, y in points]
                )


def draw_terrain(scene, terrain, tile, exposed, aerial):
    west, south, east, north = tile.bounds

    def uv(x, y):
        if aerial:
            return (x - west) / (east - west), (north - y) / (north - south)
        span = SURFACE_SPANS["Grass"]
        return x / span, -y / span

    draw_surface(scene, terrain, exposed, "Bates aerial" if aerial else "Grass", 0, uv)


def facade_strip(scene, a, b, lower, upper, style, phase, datum):
    bay, story, _ = FACADE[style]
    span = math.dist(a, b) / (4 * bay)
    bottom = 1 - (lower - datum) / story
    top = 1 - (upper - datum) / story
    scene.quad(style, [(a[0], lower, -a[1]), (b[0], lower, -b[1]), (b[0], upper, -b[1]), (a[0], upper, -a[1])],
               [(phase, bottom), (span + phase, bottom), (span + phase, top), (phase, top)])


def roof_and_walls(scene, outline, ground, top, material, detail):
    grade = ground + 1.1
    for ring in (outline.exterior, *outline.interiors):
        for a, b in zip(ring.coords, list(ring.coords)[1:]):
            phase = (.031 * a[0] + .079 * a[1]) % 1
            level = grade
            if detail and material in STREET_LEVEL:
                level = min(top - .4, grade + FACADE["Retail"][1])
                facade_strip(scene, a, b, ground, level, "Retail", phase, grade)
                facade_strip(scene, a, b, level, top, material, phase, level)
            else:
                facade_strip(scene, a, b, ground, top, material, phase, level)
    roof = "Dark roof" if material.startswith("House") else "Roof"
    for triangle in constrained_delaunay_triangles(outline).geoms:
        points = list(triangle.exterior.coords)[:3]
        if not triangle.exterior.is_ccw:
            points.reverse()
        scene.triangle(roof, [(x, top, -y) for x, y in points])


def collision_row(poly, ground, height):
    corners=list(poly.minimum_rotated_rectangle.exterior.coords)
    a,b,c=corners[:3]
    east,north=poly.minimum_rotated_rectangle.centroid.coords[0]
    return [round(v,3) for v in (east,north,ground+height*.5,math.dist(a,b)/2,
                                math.dist(b,c)/2,height/2,math.atan2(b[1]-a[1],b[0]-a[0]))]


def draw_building(scene, terrain, outline, height, material, identifier, detail, appearance_seed):
    ground = terrain.height(*outline.centroid.coords[0])
    bounds = collision_row(outline, ground, height)
    variant = variation(identifier, appearance_seed)
    if material in HOUSE_STYLES:
        material = HOUSE_STYLES[variant % len(HOUSE_STYLES)]
        if place_house(scene, outline, bounds, ground - 1.1, height + 1.1, material, variant >> 8):
            return bounds
    for wall in polygons(outline if detail else outline.simplify(2.25, preserve_topology=True)):
        roof_and_walls(scene, wall, ground - 1.1, ground + height, material, detail)
    if detail and material in {"Loft", "Office"} and 9 < height < 24 and variant % 13 < 3:
        place_windows(scene, outline, ground + .45, variant)
    return bounds


def add_landmark(scene, terrain, row):
    e,n=local((row["east"],row["north"]))
    z=terrain.height(e,n)
    if row["type"]=="monument":
        for width,height in ((32,1.3),(25,3.4),(15,9),(7.8,58),(5.5,67),(3.6,74)):
            scene.box("Stone",e,n,z,width,width,height)
        return [e,n,z+37,8,8,37,0]
    scene.box("Concrete",e,n,z-.2,40,29,.23)
    scene.box("Office",e+9,n-8,z,18,9,4)
    scene.box("Canopy",e-4,n+3,z+4.8,26,11,.65)
    scene.quad("Fountain Fuel",[
        (e-17,z+4.8,-n-8.54),(e+9,z+4.8,-n-8.54),
        (e+9,z+5.45,-n-8.54),(e-17,z+5.45,-n-8.54)],[(0,1),(1,1),(1,0),(0,0)])
    for x in (e-12,e-4,e+4):
        scene.box("Trim",x,n+3,z,.48,.48,4.8)
        scene.box("Fuel",x+1.15,n+3.6,z,.70,.95,1.62)
        scene.box("Canopy",x+1.15,n+3.6,z+.91,.76,.97,.55)
    return [e+9,n-8,z+2,9,4.5,2,0]


def street_trees(scene,terrain,tile,centers,types,keys,asphalt,building_shapes):
    used=set()
    for k in keys:
        if types[k] not in "BCD":
            continue
        line=centers[k]
        for s in range(12,int(line.length)-11,25):
            a,b=line.interpolate(s),line.interpolate(s+1)
            dx,dy=b.x-a.x,b.y-a.y
            width=WIDTHS[types[k]]+2.15
            for side in (-1,1):
                x,y=a.x-side*dy*width,a.y+side*dx*width
                p=Point(x,y)
                cell=(math.floor(x/5),math.floor(y/5))
                if cell in used or not tile.contains(p) or asphalt.distance(p)<1.45:
                    continue
                if len(building_shapes.query(p.buffer(2),predicate="intersects")):
                    continue
                seed = k * 1559 + s * 53 + side + 1
                angle = (seed % 127) * math.tau / 127
                scale = .79 + (seed % 19) * .027
                scene.add_instance(
                    ("Linden", "Elm", "Maple")[seed % 3], (x, terrain.height(x, y), -y),
                    (0, math.sin(angle / 2), 0, math.cos(angle / 2)), (scale, scale, scale),
                )
                used.add(cell)


def bake(source, destination, modelica, appearance_seed):
    destination.mkdir(parents=True, exist_ok=True)
    material_maps = material_library(source, destination)
    near_assets = residential_prototypes(True)
    far_assets = residential_prototypes(False)
    city = Path(__file__).resolve().parents[3] / "City" / "Resources/Visualization/City.glb"
    near_assets[WINDOW], kit_materials = load_city_window(city, destination)
    material_maps.update(kit_materials)
    for name, seed in (("Linden", 202), ("Elm", 115), ("Maple", 893)):
        tree = Scene()
        model_tree(tree, seed)
        near_assets[name] = tree
    terrain=Terrain(source)
    terrain.modelica(modelica)
    # Attribute snapshots are clipped for geometry; the tile index is also used for nearby static contacts.
    center, types, identifiers = roads(source)
    centerlines = {key: list(line.coords) for key, line in zip(identifiers, center)}
    decks = RoadDecks(source, terrain, centerlines)
    decks.contact.modelica(modelica.with_name("RoadDeckData.mo"))
    aerial_texture = decks.aerial()
    road_geometry=[line.buffer(WIDTHS[kind],quad_segs=3) for line,kind in zip(center,types)]
    decks.build_mesh([footprint for key, footprint in zip(identifiers, road_geometry) if key not in decks.replaced_ids])
    street_tree=STRtree(road_geometry)
    buildings=[entry for entry in footprints(source) if terrain.extent.covers(entry[0].centroid)]
    building_tree=STRtree([item[0].centroid for item in buildings])
    building_shapes=STRtree([item[0] for item in buildings])
    waters, water_index = load_water(source, ORIGIN)
    landmarks=json.loads(Path(__file__).with_name("landmarks.json").read_text())
    tiles=[]
    for row in range(terrain.row_start, terrain.row_stop):
        for col in range(terrain.col_start, terrain.col_stop):
            tile=terrain.tile(col,row)
            street_keys = [k for k in street_tree.query(tile, predicate="intersects")
                           if identifiers[k] not in decks.replaced_ids]
            asphalt=union_all([road_geometry[k].intersection(tile) for k in street_keys])
            paved = asphalt.buffer(1.35, quad_segs=2).intersection(tile)
            walk = paved.difference(asphalt)
            exposed = tile.difference(paved)
            common=Scene()
            for k in sorted(water_index.query(tile, predicate="intersects")):
                water = waters[k]
                wet = union_all(list(polygons(exposed.intersection(water.outline))))
                if wet.is_empty:
                    continue
                draw_surface(common, terrain, wet, "Water", 0, lambda x, y: (x / 4, -y / 4), water.elevation)
                draw_bank(common, terrain, water, wet.boundary.difference(tile.boundary))
                exposed = exposed.difference(wet)
            aerial = (col, row) == decks.aerial_tile
            draw_terrain(common, terrain, tile, exposed, aerial)
            # Road and ground share the grid's elevations and touch only at their edges.
            for footprint, material in ((asphalt, "Asphalt"), (walk, "Walks")):
                span = SURFACE_SPANS[material]
                draw_surface(common, terrain, footprint, material, 0, lambda x, y: (x / span, -y / span))
            for k in street_keys:
                if types[k] not in "ABC":
                    continue
                for s in range(8,int(center[k].length)-6,12):
                    start=center[k].interpolate(s)
                    finish=center[k].interpolate(s+3.1)
                    marking=LineString([start,finish]).buffer(.095,cap_style="flat").intersection(asphalt)
                    draw_surface(common,terrain,marking,"Centerline" if types[k] in "BC" else "Paint",
                                 .04,lambda x, y: (x / 2, y / 2))
            decks.draw(common, tile)
            key=f"indy-{col}-{row}"
            tile_landmarks=[item for item in landmarks if tile.covers(Point(local((item["east"],item["north"]))))]
            a,b,c,d=tile.bounds
            occupied=[k for k in building_tree.query(tile,predicate="intersects")
                      if a<=buildings[k][0].centroid.x<c and b<=buildings[k][0].centroid.y<d]
            collisions=[]
            for detail in (False,True):
                scene=Scene()
                scene.triangles.update({name:rows.copy() for name,rows in common.triangles.items()})
                collisions=[draw_building(scene, terrain, *buildings[k], detail, appearance_seed) for k in occupied]
                collisions.extend(add_landmark(scene,terrain,item) for item in tile_landmarks)
                collisions.extend(decks.obstacles(tile))
                if detail:
                    street_trees(scene,terrain,tile,center,types,street_keys,asphalt,building_shapes)
                write(scene, destination / (key+("-near.glb" if detail else "-far.glb")), detail,
                      material_maps, near_assets if detail else far_assets, {"Bates aerial": aerial_texture} if aerial else None)
            tiles.append(dict(id=key,minX=a,minZ=-d,maxX=c,maxZ=-b,near=key+"-near.glb",
                              far=key+"-far.glb",obstacles=collisions))
            print(key,len(collisions),flush=True)
    extent=[round(float(value),3) for value in terrain.extent.bounds]
    profiles=json.loads(source.resolve().parents[1].joinpath("model.json").read_text())["spawns"]
    spawns = [dict(point, up=(decks.spawn_height if point.get("deck") else terrain.height)(
        point["east"], point["north"])) for point in profiles]
    result=dict(spawns=spawns,tiles=tiles,bounds=extent, origin=ORIGIN, buildings=len(buildings),roadSegments=sum(terrain.extent.intersects(line) for line in center),
                viewDistance=3000, appearanceSeed=appearance_seed, coordinates="Local NAD83 UTM zone 16N grid east, grid north, up in metres.",
                attribution="City of Indianapolis and Marion County GIS · USGS 3DEP · Indiana Geographic Information Office",
                roadKilometres=round(sum(line.intersection(terrain.extent).length for line in center)/1000,1),
                relief=round(float(np.ptp(terrain.heights)),1),
                paths=[[(round(x,1),round(y,1)) for x,y in line.simplify(2.25).coords]
                       for line,kind in zip(center,types) if kind in "ABCD" and terrain.extent.intersects(line)])
    (destination/"districts.json").write_text(json.dumps(result,separators=(",",":")),encoding="utf-8")
    manifest = {
        "tiles": "districts.json",
        "environment": {"wind": 4.2},
        "fog": {"near": 220, "far": 1630},
        "lighting": {
            "sky": "#b4cde1",
            "ambient": {"sky": "#d7eaff", "ground": "#6b6250", "intensity": 1.28},
            "sun": {"directionENU": [-.76, -.56, .68], "color": "#fff0d6", "intensity": 2.5},
            "shadows": {"span": 152, "size": 1536},
        },
    }
    (destination/"manifest.json").write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path)
    parser.add_argument("destination", type=Path)
    parser.add_argument("modelica", type=Path)
    parser.add_argument("--appearance-seed", type=int, default=0)
    args = parser.parse_args()
    bake(args.source, args.destination, args.modelica, args.appearance_seed)
