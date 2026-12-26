"""Extract reproducible Lafayette scenery data from OSM and measured canopy heights."""
import argparse
import gzip
import json
from pathlib import Path
from random import Random
import re
from statistics import median

from PIL import Image
from shapely import affinity, constrained_delaunay_triangles, union_all
from shapely.geometry import MultiPolygon, Point, box, shape
from shapely.geometry.polygon import orient
from shapely.ops import transform
from shapely.strtree import STRtree

from local_grid import BOUNDS, EAST_SCALE, FEET, LATITUDE, LONGITUDE, NORTH_SCALE, REGION

SOURCE = Path(__file__).resolve().parent
RESIDENTIAL = {"house", "detached", "semidetached_house", "terrace", "residential", "bungalow", "apartments"}


class Surface:
    def __init__(self, folder):
        west, south, east, north = REGION
        self.width, self.depth = (east - west) / 2, (north - south) / 2
        self.tiles = {
            (i, j): [Image.open(folder / f"region-{name}-{i}-{j}.tif") for name in ("dsm", "dtm")]
            for i in range(2) for j in range(2)
        }

    def above_ground(self, east, north):
        x, y = east - REGION[0], north - REGION[1]
        i, j = int(x >= self.width), int(y >= self.depth)
        u, v = x / self.width - i, 1 - (y / self.depth - j)
        dsm, dtm = self.tiles[i, j]
        col = min(dsm.width - 1, max(0, int(u * dsm.width)))
        row = min(dsm.height - 1, max(0, int(v * dsm.height)))
        return (dsm.getpixel((col, row)) - dtm.getpixel((col, row))) * FEET


def feature_stream(path):
    with path.open() as stream:
        for line in stream:
            yield json.loads(line.lstrip("\x1e"))


def metres(x, y):
    return (x - LONGITUDE) * EAST_SCALE, (y - LATITUDE) * NORTH_SCALE


def dimension(value):
    match = re.fullmatch(r"\s*(\d+(?:\.\d+)?)\s*(m|ft|')?\s*", value or "")
    if not match:
        return 0
    return float(match[1]) * (FEET if match[2] in ("ft", "'") else 1)


def building_height(polygon, tags, sensor):
    height = dimension(tags.get("height"))
    if height >= 1:
        return min(120, height)
    levels = dimension(tags.get("building:levels"))
    if levels >= 1:
        return min(120, levels * 3.2 + dimension(tags.get("roof:height")))
    point = polygon.representative_point()
    samples = [sensor.above_ground(point.x, point.y)]
    exterior = polygon.exterior
    for index in (0.12, 0.36, 0.62, 0.86):
        vertex = exterior.interpolate(index, normalized=True)
        x, y = (point.x + vertex.x) / 2, (point.y + vertex.y) / 2
        if polygon.contains(Point(x, y)):
            samples.append(sensor.above_ground(x, y))
    observed = median(samples)
    kind = tags["building"]
    if 2.5 <= observed <= (24 if kind in RESIDENTIAL else 100):
        return observed
    if kind in {"garage", "garages", "shed", "carport"}:
        return 3.1
    return 6.5 if polygon.area < 340 else 10.2


def rings(polygon):
    return [[[round(x, 2), round(y, 2)] for x, y in ring.coords[:-1]]
            for ring in (polygon.exterior, *polygon.interiors)]


def footprints(features, sensor):
    region = box(*REGION)
    layout = (SOURCE.parents[1] / "Layout.mo").read_text()
    table = re.search(r"buildings\[\d+,7\]=\[(.*?)\]", layout, re.S)[1]
    airport = []
    for line in table.split(";"):
        x, y, _, hx, hy, _, yaw = map(float, line.split(","))
        airport.append(affinity.rotate(box(x-hx, y-hy, x+hx, y+hy), yaw, origin=(x,y), use_radians=True))
    owned = STRtree(airport)
    for feature in features:
        tags = feature["properties"]
        geometry = feature["geometry"]
        if geometry["type"] not in ("Polygon", "MultiPolygon") or tags.get("building") in (None, "roof", "no"):
            continue
        footprint = transform(metres, shape(geometry)).simplify(.18)
        if not footprint.is_valid:
            footprint = footprint.buffer(0)
        polygons = footprint.geoms if isinstance(footprint, MultiPolygon) else (footprint,)
        for polygon in polygons:
            if polygon.is_empty or polygon.area < 6 or not region.covers(polygon.representative_point()):
                continue
            if any(polygon.intersection(airport[i]).area > .36 * polygon.area for i in owned.query(polygon)):
                continue
            yield (feature["id"], tags["building"], round(building_height(polygon,tags,sensor), 2),
                   tags.get("roof:shape"), round(dimension(tags.get("roof:height")), 2), rings(orient(polygon))), polygon


def mapped_trees(features, sensor):
    for item in features:
        geometry = item["geometry"]
        if geometry["type"] != "Point" or item["properties"].get("natural") != "tree":
            continue
        x,y = metres(*geometry["coordinates"])
        if not (REGION[0] <= x < REGION[2] and REGION[1] <= y < REGION[3]):
            continue
        measured = sensor.above_ground(x,y)
        height = dimension(item["properties"].get("height")) or (measured if 4 < measured < 36 else 12)
        color = 3 if item["properties"].get("leaf_type") == "needleleaved" else 0
        yield [round(x,1),round(y,1),round(height,1),1,color]


def measured_canopy(sensor, imagery, tree_points, polygons):
    west,south,east,north = REGION
    footprints = STRtree(polygons)
    mapped = STRtree([Point(x,y) for x,y,*_ in tree_points])
    random = Random(734996)
    for northing in range(south+12,north-12,26):
        for easting in range(west+12,east-12,26):
            x,y = easting+random.uniform(-10,10), northing+random.uniform(-10,10)
            if BOUNDS[0] <= x <= BOUNDS[2] and BOUNDS[1] <= y <= BOUNDS[3]:
                continue
            height = sensor.above_ground(x,y)
            if not 4.7 < height < 37:
                continue
            u = int(imagery.width * (x-west)/(east-west))
            v = int(imagery.height * (north-y)/(north-south))
            red,green,blue = imagery.getpixel((u,v))
            if green <= red*1.015 or blue >= green*.89:
                continue
            point = Point(x,y)
            if len(footprints.query(point,predicate="intersects")) or len(mapped.query(point.buffer(7))):
                continue
            yield [round(x,1),round(y,1),round(height,1),round(random.uniform(.8,1.16),2),random.randrange(4)]


def write_gzip(file, data):
    file.write_bytes(gzip.compress(json.dumps(data,separators=(",",":")).encode(),mtime=0))


def valley_snapshot(sensor, imagery):
    """Fill in wooded stands around the airport only where foliage covers adjacent pixels."""
    west,south,east,north = REGION
    random = Random(27351)
    trees = []
    for y in range(BOUNDS[1]+8, BOUNDS[3], 12):
        for x in range(BOUNDS[0]+8, BOUNDS[2], 12):
            px, py = x+random.uniform(-4,4), y+random.uniform(-4,4)
            height = sensor.above_ground(px,py)
            if not 6 < height < 35:
                continue
            u = int(imagery.width * (px-west)/(east-west))
            v = int(imagery.height * (north-py)/(north-south))
            samples = [imagery.getpixel((u+i,v+j)) for i,j in ((0,0),(1,0),(-1,0),(0,1),(0,-1))]
            if sum(g>r*1.04 and b<g*.88 for r,g,b in samples) >= 4:
                trees.append([round(px,1),round(py,1),round(height,1)])
    write_gzip(SOURCE / "valley-canopy.json.gz",trees)
    print(len(trees), "woodland crowns")


def water_snapshot(folder):
    """Preserve islands and leave the photographic bridge decks uncovered."""
    water, decks = [], []
    for feature in feature_stream(folder / "hydro.geojsonseq"):
        tags = feature["properties"]
        geom = transform(metres, shape(feature["geometry"]))
        if tags.get("bridge") and tags.get("bridge") != "no":
            decks.append(geom.buffer(6 if "highway" in tags else 3))
        elif geom.area > 300 and tags.get("intermittent") != "yes":
            water.append(geom.buffer(0))
    surface = union_all(water).intersection(box(*REGION)).difference(union_all(decks)).simplify(1.5)
    triangles = [rings(orient(triangle))[0] for triangle in constrained_delaunay_triangles(surface).geoms]
    write_gzip(SOURCE / "openstreetmap-water.json.gz", {
        "source":"OpenStreetMap contributors", "license":"ODbL-1.0",
        "timestamp":(folder / "osm-timestamp.txt").read_text().strip(), "triangles":triangles})
    print(f"{surface.area/1e6:.2f} square km of water, {len(triangles)} triangles")


def extract(folder):
    water_snapshot(folder)
    sensor = Surface(folder)
    source = folder / "osm-scenery.geojsonseq"
    entries = list(footprints(feature_stream(source),sensor))
    buildings, polygons = zip(*entries)
    trees = list(mapped_trees(feature_stream(source),sensor))
    aerial = Image.open(SOURCE / "region.jpg").convert("RGB")
    valley_snapshot(sensor,aerial)
    canopy = list(measured_canopy(sensor,aerial,trees,polygons))
    write_gzip(SOURCE / "openstreetmap-buildings.json.gz", {
        "source":"OpenStreetMap contributors",
        "license":"ODbL-1.0",
        "timestamp":(folder / "osm-timestamp.txt").read_text().strip(),
        "buildings":buildings, "trees":trees})
    write_gzip(SOURCE / "regional-canopy.json.gz",canopy)
    print(f"{len(buildings)} building footprints, {len(trees)} mapped trees, {len(canopy)} sampled crowns")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("snapshot",type=Path)
    extract(parser.parse_args().snapshot)
