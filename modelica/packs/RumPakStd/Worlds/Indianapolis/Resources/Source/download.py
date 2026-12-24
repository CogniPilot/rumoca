"""Fetch a fixed downtown Indianapolis extent from IndyGIS and USGS 3DEP."""

from concurrent.futures import ThreadPoolExecutor
import gzip
import io
import json
from pathlib import Path
import sys
from time import sleep
from urllib.error import URLError
from urllib.parse import urlencode
from urllib.request import urlopen

import numpy as np
from PIL import Image
from shapely import make_valid
from shapely.geometry import Polygon, box, mapping

BOUNDS = "-86.225,39.733,-86.105,39.803"
SPACING = (574556.1027229063 - 570972.8081467038) / 257 * 4
BASE_WEST = 570972.8081467038 + SPACING / 8
BASE_SOUTH = 4400005.812790179 + SPACING / 8
TILE_ORIGIN = (-11, -3)
COLUMNS, ROWS = 193, 137
METRIC_CRS = 26916
INDY = "https://gis.indy.gov/server/rest/services/OpenData"
DEM = "https://elevation.nationalmap.gov/arcgis/rest/services/3DEPElevation/ImageServer/exportImage"
ROADS = INDY + "/OpenData_Transportation/MapServer/13/query"
BUILDINGS = INDY + "/OpenData_Boundaries/FeatureServer/12/query"
HYDRO = INDY + "/OpenData_Hydro/MapServer"
NHD = "https://gisdata.in.gov/server/rest/services/Hosted/NHD_Local_Resolution_RO/FeatureServer"
# Local water levels sampled from the Indiana 1 m DEM in NAVD88 metres.
WATER = (
    ("Central Canal", HYDRO + "/0", "OBJECTID=1", "Concrete", (4402241, 212.6, 0)),
    ("Pond", HYDRO + "/1", "OBJECTID=1844", "Ground", (4400824, 217.8, 0)),
    ("Pleasant Run", NHD + "/2", "objectid=417", "Ground", (4400040, 215.2, .0046)),
)
# Estimated river stages sampled from the USGS 3DEP grid, in NAVD88 metres.
RIVER_STAGES = {
    "White River": [(4398650, 204.1), (4401500, 204.15), (4401900, 206.65),
                    (4403500, 207.1), (4404580, 207.35), (4404790, 210.35), (4406300, 210.43)],
    "Eagle Creek": [(4398650, 204.66), (4400200, 206.1), (4401400, 207.0),
                    (4402450, 209.3), (4403100, 210.95)],
    "Fall Creek": [(4403600, 207.45), (4404700, 207.55), (4405150, 208.25),
                   (4405800, 210.35), (4406300, 211.8)],
}
WATER += tuple((name, HYDRO + "/2", f"OBJECTID={key}", "Ground", (0, 0, 0))
               for name, key in (("White River", 651), ("Eagle Creek", 649), ("Fall Creek", 656)))


def read(url, **query):
    address = url + ("?" + urlencode(query) if query else "")
    for attempt in range(3):
        try:
            with urlopen(address, timeout=80) as reply:
                return reply.read()
        except URLError:
            if attempt == 2:
                raise
            sleep(attempt + 1)


def rows(source, fields):
    envelope = dict(f="json", where="1=1", geometry=BOUNDS, geometryType="esriGeometryEnvelope", inSR=4326)
    result = json.loads(read(source, **envelope, returnIdsOnly="true"))
    ids = sorted(result["objectIds"])
    pages = [ids[start:start+350] for start in range(0, len(ids), 350)]

    def batch(page):
        data = json.loads(read(source, f="json", objectIds=",".join(map(str, page)), outSR=METRIC_CRS,
                               outFields=fields, maxAllowableOffset=.45))
        if data.get("exceededTransferLimit"):
            raise ValueError("IndyGIS returned a truncated page")
        return data["features"]

    with ThreadPoolExecutor(max_workers=4) as pool:
        features = [feature for result in pool.map(batch, pages) for feature in result]
    if len(features) != len(ids):
        raise ValueError("IndyGIS returned an incomplete layer")
    return features


def export_terrain(dest):
    west = BASE_WEST + TILE_ORIGIN[0] * SPACING * 8
    south = BASE_SOUTH + TILE_ORIGIN[1] * SPACING * 8
    bounds = (west - SPACING / 2, south - SPACING / 2,
              west + (COLUMNS - .5) * SPACING, south + (ROWS - .5) * SPACING)
    options = dict(bbox=",".join(map(str, bounds)), bboxSR=METRIC_CRS, imageSR=METRIC_CRS,
                   size=f"{COLUMNS},{ROWS}", format="tiff", pixelType="F32",
                   interpolation="RSP_BilinearInterpolation")
    metadata = json.loads(read(DEM, f="json", **options))
    with Image.open(io.BytesIO(read(metadata["href"]))) as image:
        samples = np.array(image)
    if samples.shape != (ROWS, COLUMNS) or not np.isfinite(samples).all() or samples.min() < 100:
        raise ValueError("3DEP returned an invalid elevation grid")
    # Pin the previously validated downtown surface, including the deck approaches.
    pinned = Path(__file__).with_name("downtown-terrain.tif")
    with Image.open(pinned) as image:
        samples[48:113, 88:153] = np.asarray(image)[::4, ::4]
    Image.fromarray(samples).save(dest / "terrain.tif", compression="tiff_deflate")
    profile = dict(west=west, south=south, spacing=SPACING, tileOrigin=TILE_ORIGIN, extent=metadata["extent"])
    dest.joinpath("terrain.json").write_text(json.dumps(profile, indent=2) + "\n", encoding="utf-8")


def export_water(dest):
    bounds = json.loads(dest.joinpath("terrain.json").read_text())["extent"]
    clip = box(bounds["xmin"], bounds["ymin"], bounds["xmax"], bounds["ymax"])
    # The Pleasant Run entry includes other watercourses outside the pilot area.
    downtown = box(BASE_WEST - SPACING / 8, BASE_SOUTH - SPACING / 8,
                   BASE_WEST + 64 * SPACING + SPACING / 8, BASE_SOUTH + 64 * SPACING + SPACING / 8)
    features = []
    for name, layer, predicate, bank, level in WATER:
        response = json.loads(read(layer + "/query", f="json", where=predicate, outSR=METRIC_CRS,
                                   outFields="", maxAllowableOffset=.45, geometryPrecision=2))
        records = response.get("features", [])
        if len(records) != 1 or response.get("exceededTransferLimit"):
            raise ValueError(f"Expected one complete water feature for {name}: {response.get('error')}")
        footprint = Polygon()
        for ring in records[0]["geometry"]["rings"]:
            footprint = footprint.symmetric_difference(make_valid(Polygon(ring)))
        footprint = footprint.intersection(downtown if name == "Pleasant Run" else clip).normalize()
        if footprint.is_empty:
            raise ValueError(f"{name} falls outside the Indianapolis terrain")
        features.append(dict(name=name, source=layer, query=predicate, bank=bank,
                             level=level, geometry=mapping(footprint)))
        if name in RIVER_STAGES:
            features[-1]["stations"] = RIVER_STAGES[name]
    dest.joinpath("water.json").write_text(json.dumps(
        dict(crs=METRIC_CRS, verticalDatum="NAVD88", features=features), separators=(",", ":")
    ) + "\n", encoding="utf-8")


def download(destination):
    with ThreadPoolExecutor() as pool:
        roads = pool.submit(rows, ROADS, "OBJECTID,FULL_STNAME,STRCLASS,STRLEVEL,STRSUBTYPE,OPER_STATUS")
        buildings = pool.submit(rows, BUILDINGS, "OBJECTID")
        terrain = pool.submit(export_terrain, destination)
        for name, result in (("roads", roads), ("buildings", buildings)):
            records = {row["attributes"]["OBJECTID"]: row for row in result.result()}
            pinned = Path(__file__).with_name(f"downtown-{name}.json.gz")
            with gzip.open(pinned, "rt", encoding="utf-8") as file:
                records.update({row["attributes"]["OBJECTID"]: row for row in json.load(file)})
            with gzip.GzipFile(filename=destination / f"{name}.json.gz", mode="wb", mtime=0) as file:
                file.write(json.dumps([records[key] for key in sorted(records)], separators=(",", ":")).encode())
        terrain.result()
    print(f"{len(roads.result()):,} road records and {len(buildings.result()):,} building footprints")


if __name__ == "__main__":
    destination = Path(sys.argv[1])
    destination.mkdir(parents=True, exist_ok=True)
    if "--water-only" not in sys.argv[2:]:
        download(destination)
    export_water(destination)
