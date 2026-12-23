"""Fetch a fixed downtown Indianapolis extent from IndyGIS and USGS 3DEP."""

from concurrent.futures import ThreadPoolExecutor
import json
from pathlib import Path
import sys
from time import sleep
from urllib.error import URLError
from urllib.parse import urlencode
from urllib.request import urlopen

BOUNDS = "-86.170,39.747,-86.131,39.779"
METRIC_CRS = 26916
INDY = "https://gis.indy.gov/server/rest/services/OpenData"
DEM = "https://elevation.nationalmap.gov/arcgis/rest/services/3DEPElevation/ImageServer/exportImage"
ROADS = INDY + "/OpenData_Transportation/MapServer/13/query"
BUILDINGS = INDY + "/OpenData_Boundaries/FeatureServer/12/query"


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
    options = dict(bbox=BOUNDS, bboxSR=4326, imageSR=METRIC_CRS, size="257,257",
                   format="tiff", pixelType="F32", interpolation="RSP_BilinearInterpolation")
    metadata = json.loads(read(DEM, f="json", **options))
    dest.joinpath("terrain.json").write_text(json.dumps(metadata), encoding="utf-8")
    image = read(metadata["href"])
    if image[:4] not in (b"II*\0", b"MM\0*"):
        raise ValueError("3DEP returned a non-TIFF response")
    dest.joinpath("terrain.tif").write_bytes(image)


destination = Path(sys.argv[1])
destination.mkdir(parents=True, exist_ok=True)
with ThreadPoolExecutor() as pool:
    roads = pool.submit(rows, ROADS, "OBJECTID,FULL_STNAME,STRCLASS,STRLEVEL,STRSUBTYPE,OPER_STATUS")
    buildings = pool.submit(rows, BUILDINGS, "OBJECTID")
    terrain = pool.submit(export_terrain, destination)
    destination.joinpath("roads.json").write_text(json.dumps(roads.result(), separators=(",", ":")), encoding="utf-8")
    destination.joinpath("buildings.json").write_text(json.dumps(buildings.result(), separators=(",", ":")), encoding="utf-8")
    terrain.result()
print(f"{len(roads.result()):,} road records and {len(buildings.result()):,} building footprints")
