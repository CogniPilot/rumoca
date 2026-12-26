"""Project the FAA runway survey and imagery-based scenery data into local metres."""
import argparse
import csv
import io
import json
from math import atan2, cos, radians, sin
from pathlib import Path
from random import Random
from statistics import median
from zipfile import ZipFile

from PIL import Image

from local_grid import (AIRFIELD, BOUNDS, DATUM, FEET, LATITUDE, LONGITUDE, REGION, REGION_CELLS,
                        REGION_SPACING, SPACING, WEB_CENTRE, WEB_SCALE, enu, region_axis)
from regional_data import extract as extract_regional

SOURCE = Path(__file__).resolve().parent
WORLD = SOURCE.parent.parent


def raster_pixel(image, east, north, bounds=BOUNDS):
    tags = getattr(image, "tag_v2", {})
    if 33550 in tags and 33922 in tags:
        dx, dy, _ = image.tag_v2[33550]
        _, _, _, left, top, _ = image.tag_v2[33922]
        u = (WEB_CENTRE[0] + east * WEB_SCALE[0] - left) / dx
        v = (top - WEB_CENTRE[1] - north * WEB_SCALE[1]) / dy
    else:
        west, south, east_max, north_max = bounds
        u = image.width * (east - west) / (east_max - west)
        v = image.height * (north_max - north) / (north_max - south)
    return (min(image.width - 1, max(0, int(u))), min(image.height - 1, max(0, int(v))))


def grid_sample(grid, east, north):
    west, south, _, _ = BOUNDS
    x, y = (east - west) / SPACING, (north - south) / SPACING
    col, row = min(len(grid[0]) - 2, int(x)), min(len(grid) - 2, int(y))
    col, row = max(0, col), max(0, row)
    u, v = min(1, max(0, x - col)), min(1, max(0, y - row))
    a, b = grid[row][col:col + 2]
    c, d = grid[row + 1][col:col + 2]
    return a + u * (b - a) + v * (c - a) if u + v <= 1 else d + (1 - u) * (c - d) + (1 - v) * (b - d)


def grid_heights(dtm):
    west, south, east, north = BOUNDS
    return [
        [round(dtm.getpixel(raster_pixel(dtm, x, y)) * FEET - DATUM, 2)
         for x in range(west, east + 1, SPACING)]
        for y in range(south, north + 1, SPACING)
    ]


def regional_heights(local_grid, regional_dtm):
    west, south, east, north = BOUNDS
    return [
        [local_grid[(y - south) // SPACING][(x - west) // SPACING]
         if west <= x <= east and south <= y <= north
         else round(regional_dtm.getpixel(raster_pixel(regional_dtm, x, y, REGION)) * FEET - DATUM, 2)
         for x in region_axis(0)]
        for y in region_axis(1)
    ]


def nasr(archive):
    records = {}
    with ZipFile(archive) as source:
        for kind, file in (("dimension", "APT_RWY.csv"), ("endpoint", "APT_RWY_END.csv")):
            with source.open(file) as stream:
                records[kind] = {row.get("RWY_END_ID", row["RWY_ID"]): row
                                for row in csv.DictReader(io.TextIOWrapper(stream, encoding="utf-8-sig"))
                                if row["ARPT_ID"] == "LAF"}
    runways = []
    displaced = []
    for a, b in [("10", "28"), ("05", "23")]:
        ends = [records["endpoint"][name] for name in (a, b)]
        start, end = [enu(float(row["LONG_DECIMAL"]), float(row["LAT_DECIMAL"])) for row in ends]
        heading = atan2(end[1] - start[1], end[0] - start[0])
        dimension = records["dimension"][a + "/" + b]
        runways.append((*start, heading, FEET * float(dimension["RWY_LEN"]), FEET * float(dimension["RWY_WIDTH"])))
        displaced.append(tuple(FEET * float(row["DISPLACED_THR_LEN"] or 0) for row in ends))
    return runways, displaced


def airport_buildings(grid, dtm, dsm):
    source = json.loads((SOURCE / "airport-buildings.json").read_text())
    west, south, east, north = source["image"]["extent"]
    width, height = source["image"]["size"]
    dx, dy = (east - west) / width, (north - south) / height
    for name, kind, px, py, length, breadth, heading, estimated_height in source["buildings"]:
        xo, yo = west + px * dx, north - py * dy
        yaw = radians(heading)
        height_samples = []
        for a in (-0.25, 0, 0.25):
            for b in (-0.24, 0, 0.24):
                tx = xo + a * dx * length * cos(yaw) - b * dy * breadth * sin(yaw)
                ty = yo + a * dx * length * sin(yaw) + b * dy * breadth * cos(yaw)
                top = dsm.getpixel(raster_pixel(dsm, tx, ty, AIRFIELD))
                base = dtm.getpixel(raster_pixel(dtm, tx, ty, AIRFIELD))
                height_samples.append((top - base) * FEET)
        observed = median(height_samples)
        # Use a stereo estimate only where the height signal is plausible for
        # the feature and the sample cluster lands principally inside its roof.
        building_height = round(observed, 1) if kind != "tower" and estimated_height * 0.6 <= observed <= estimated_height * 1.5 else estimated_height
        floor = grid_sample(grid, xo, yo)
        yield name, kind, (xo, yo, floor + building_height / 2, length * dx / 2,
                           breadth * dy / 2, building_height / 2, yaw)


def table(name, rows, precision, description):
    width = len(rows[0])
    body = ";\n".join("    " + ",".join(f"{x:.{precision}f}" for x in row) for row in rows)
    return f'  constant Real {name}[{len(rows)},{width}]=[\n{body}] "{description}";'


def write_layout(nasr_file, buildings):
    runways, displacements = nasr(nasr_file)
    names = ",\n".join(f"    {json.dumps(name + '|' + kind)}" for name, kind, _ in buildings)
    layout = [
        "within RumPakStd.Worlds.PurdueAirport;",
        'package Layout "Runway survey and shared airport obstacle footprints"',
        f'  constant Real latitude(unit="deg")={LATITUDE};',
        f'  constant Real longitude(unit="deg")={LONGITUDE};',
        f'  constant Real elevation(unit="m")={DATUM:.4f} "Local datum, 606 ft MSL";',
        table("runways", runways, 8, "10/28 and 05/23. ENU east, north, heading, length, width"),
        table("thresholdDisplacement", displacements, 4, "Metres from each surveyed runway end"),
        table("buildings", [row for _, _, row in buildings], 5, "Centre, half extents, and yaw, in shared obstacle-box order"),
        f'  constant String buildingDescription[{len(buildings)}]={{\n{names}}};',
        "end Layout;",
    ]
    (WORLD / "Layout.mo").write_text("\n".join(layout) + "\n")


def write_terrain(grid):
    west, south, east, north = BOUNDS
    terrain = [
        "within RumPakStd.Worlds.PurdueAirport;",
        'package TerrainData "USGS 3DEP heights on a 100 m airport grid and a 400 m regional grid"',
        f"  constant Integer rows={len(grid)};",
        f"  constant Integer columns={len(grid[0])};",
        f'  constant Real west(unit="m")={west};',
        f'  constant Real south(unit="m")={south};',
        f'  constant Real east(unit="m")={east};',
        f'  constant Real north(unit="m")={north};',
        f'  constant Real spacing(unit="m")={SPACING};',
        f'  constant Real regionalSpacing(unit="m")={REGION_SPACING};',
        f'  constant Integer westCells={REGION_CELLS[0]};',
        f'  constant Integer southCells={REGION_CELLS[1]};',
        table("height", grid, 2, "Orthometric height relative to the airport datum"),
        "end TerrainData;",
    ]
    (WORLD / "TerrainData.mo").write_text("\n".join(terrain) + "\n")


def select_tree(dsm, dtm, imagery, east, north):
    sensor_height = dsm.getpixel(raster_pixel(dsm, east, north))
    ground_height = dtm.getpixel(raster_pixel(dtm, east, north))
    r, g, b = imagery.getpixel(raster_pixel(imagery, east, north))
    height = (sensor_height - ground_height) * FEET
    return height if 4.8 < height < 33 and g > r * 1.03 and b < g * 0.89 else 0


def place_trees(dsm, dtm, imagery):
    west, south, east, north = BOUNDS
    rng = Random(67431)
    for y in range(south + 12, north - 10, 17):
        for x in range(west + 12, east - 10, 17):
            p = (x + rng.uniform(-6.5, 6.5), y + rng.uniform(-6.5, 6.5))
            height = select_tree(dsm, dtm, imagery, *p)
            if not height or rng.random() > 0.28:
                continue
            yield [round(p[0], 1), round(p[1], 1), round(height, 1), round(rng.uniform(0.74, 1.0), 2), rng.randrange(4)]


def extract(snapshot):
    dtm = Image.open(snapshot / "overview-dtm.tif")
    dsm = Image.open(snapshot / "overview-dsm.tif")
    imagery = Image.open(snapshot / "approaches.jpg").convert("RGB")
    grid = grid_heights(dtm)
    buildings = list(airport_buildings(grid, Image.open(snapshot / "airfield-dtm.tif"),
                                      Image.open(snapshot / "airfield-dsm.tif")))
    write_layout(snapshot / "nasr.zip", buildings)
    write_terrain(regional_heights(grid, Image.open(snapshot / "region-dtm.tif")))
    trees = list(place_trees(dsm, dtm, imagery))
    (SOURCE / "trees.json").write_text(json.dumps(trees, separators=(",", ":")) + "\n")
    print(f"{len(buildings)} airport building blocks, {len(trees)} airport tree clusters")
    extract_regional(snapshot)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("snapshot", type=Path)
    extract(parser.parse_args().snapshot)
