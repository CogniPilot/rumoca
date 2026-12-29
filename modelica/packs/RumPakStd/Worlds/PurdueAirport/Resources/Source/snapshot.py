"""Fetch dated scenery sources for the Purdue Airport bake."""
import argparse
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from subprocess import check_call, check_output
from urllib.parse import urlencode
from urllib.request import urlopen

from PIL import Image

from local_grid import AIRFIELD, BOUNDS, EAST_SCALE, LATITUDE, LONGITUDE, NORTH_SCALE, REGION, web_bounds

FAA = "https://nfdc.faa.gov/webContent/28DaySub/extra/24_Dec_2026_APT_CSV.zip"
INDIANA = "https://di-ingov.img.arcgis.com/arcgis/rest/services/DynamicWebMercator/"
USDA = "https://apps.geo.fpac.usda.gov/geo-imagery/rest/services/naip/conus_naip/ImageServer"
OSM = "https://download.geofabrik.de/north-america/us/indiana-latest.osm.pbf"


def fetch(target, url, **params):
    if target.exists():
        return
    params = "?" + urlencode(params) if params else ""
    with urlopen(url + params, timeout=120) as response:
        data = response.read()
        if response.headers.get_content_type() == "application/json":
            raise RuntimeError(f"Image service did not return {target.name}")
    target.write_bytes(data)


def image(target, server, bounds, size, raster, **params):
    fetch(target, server + "/exportImage", bbox=",".join(map(str, web_bounds(bounds))),
          bboxSR=3857, imageSR=3857, size=size, format=raster, f="image",
          adjustAspectRatio="false", **params)


def flight_charts(folder):
    """Request the published overview levels, including transparent gaps over open water."""
    folder.mkdir(parents=True, exist_ok=True)
    for file, half, pixels, fmt in (("lafayette.jpg", 72000, 3072, "jpg"),
                                    ("midwest.png", 320000, 1536, "png32")):
        # The statewide overviews combine vintages. A single year filter can return empty tiles.
        target = folder / file
        image(target, USDA, (-half, -half, half, half), f"{pixels},{pixels}", fmt,
              bandIds="0,1,2", compressionQuality=88)
        with Image.open(target) as overview:
            if overview.size != (pixels, pixels) or not overview.getbbox():
                raise ValueError(f"Invalid NAIP chart image at {target}")
            if fmt == "png32" and "A" not in overview.getbands():
                raise ValueError(f"Missing water mask in {file}")


def region_image(folder, visual):
    target = folder / "region.jpg"
    if target.exists():
        return
    # A single region request exceeds the service's mosaic tile limit.
    west, south, east, north = REGION
    width, height, north_rows = 4096, 3413, 1707
    middle = north - (north - south) * north_rows / height
    strips = (("north", (west, middle, east, north), north_rows, 0),
              ("south", (west, south, east, middle), height - north_rows, north_rows))
    mosaic = Image.new("RGB", (width, height))
    for side, bounds, rows, offset in strips:
        tile = folder / f"region-{side}.jpg"
        image(tile, USDA, bounds, f"{width},{rows}", "jpg", **visual)
        with Image.open(tile) as strip:
            if strip.size != (width, rows):
                raise RuntimeError(f"Unexpected dimensions for {tile.name}: {strip.size}")
            mosaic.paste(strip, (0, offset))
    mosaic.save(target, quality=83)

def regional_rasters(folder, pool, dtm, dsm):
    west, south, east, north = REGION
    width, depth = (east - west) // 2, (north - south) // 2
    for i in range(2):
        for j in range(2):
            bounds = (west + i * width, south + j * depth,
                      west + (i + 1) * width, south + (j + 1) * depth)
            for name, server in (("dtm", dtm), ("dsm", dsm)):
                yield pool.submit(image, folder / f"region-{name}-{i}-{j}.tif", server,
                                  bounds, f"{width // 5},{depth // 5}", "tiff", pixelType="F32")


def capture_osm(folder):
    output = folder / "osm-scenery.geojsonseq"
    if output.exists() and (folder / "hydro.geojsonseq").exists():
        return
    state = folder / "indiana.osm.pbf"
    fetch(state, OSM)
    source = folder / "lafayette.osm.pbf"
    filtered = folder / "scenery.osm.pbf"
    west, south, east, north = REGION
    # Include edge-crossing buildings and their complete multipolygons.
    bbox = (LONGITUDE + (west - 500) / EAST_SCALE, LATITUDE + (south - 500) / NORTH_SCALE,
            LONGITUDE + (east + 500) / EAST_SCALE, LATITUDE + (north + 500) / NORTH_SCALE)
    check_call(["osmium", "extract", "--overwrite", "--strategy=smart", "-b",
                ",".join(map(str, bbox)), state, "-o", source])
    check_call(["osmium", "tags-filter", "--overwrite", source, "n/natural=tree", "wr/building", "-o", filtered])
    check_call(["osmium", "export", "--geometry-types=point,polygon", "--add-unique-id=type_id",
                "-f", "geojsonseq", "--overwrite", filtered, "-o", output])
    hydro = folder / "hydro.osm.pbf"
    check_call(["osmium", "tags-filter", "--overwrite", source, "wr/natural=water",
                "wr/waterway=riverbank", "w/bridge", "-o", hydro])
    check_call(["osmium", "export", "--geometry-types=linestring,polygon", "--add-unique-id=type_id",
                "-f", "geojsonseq", "--overwrite", hydro, "-o", folder / "hydro.geojsonseq"])
    timestamp = check_output(["osmium", "fileinfo", "-g", "header.option.timestamp", state], text=True)
    (folder / "osm-timestamp.txt").write_text(timestamp)


def capture(folder, update_osm):
    folder.mkdir(parents=True, exist_ok=True)
    dtm = INDIANA + "Indiana_2016_2020_DEM/ImageServer"
    dsm = INDIANA + "Indiana_2025_LeafOn_DSM/ImageServer"
    visual = {"bandIds": "0,1,2", "compressionQuality": 86,
              "mosaicRule": '{"where":"year_ts=2025"}'}
    with ThreadPoolExecutor(max_workers=7) as pool:
        requests = [
            pool.submit(fetch, folder / "nasr.zip", FAA),
            pool.submit(image, folder / "approaches.jpg", USDA, BOUNDS, "4096,2560", "jpg", **visual),
            pool.submit(image, folder / "airfield.jpg", USDA, AIRFIELD, "4096,1946", "jpg", **visual),
            pool.submit(region_image, folder, visual),
            pool.submit(image, folder / "overview-dtm.tif", dtm, BOUNDS, "1280,800", "tiff", pixelType="F32"),
            pool.submit(image, folder / "region-dtm.tif", dtm, REGION, "1200,1000", "tiff", pixelType="F32"),
            pool.submit(image, folder / "airfield-dtm.tif", dtm, AIRFIELD, "2420,1150", "tiff", pixelType="F32"),
            pool.submit(image, folder / "overview-dsm.tif", dsm, BOUNDS, "1280,800", "tiff", pixelType="F32"),
            pool.submit(image, folder / "airfield-dsm.tif", dsm, AIRFIELD, "2420,1150", "tiff", pixelType="F32"),
        ]
        requests.extend(regional_rasters(folder, pool, dtm, dsm))
        if update_osm:
            requests.append(pool.submit(capture_osm, folder))
        for request in requests:
            request.result()


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path, help="Directory for the FAA and image snapshots")
    parser.add_argument("--include-osm", action="store_true", help="Fetch a new OpenStreetMap snapshot when no local snapshot exists")
    parser.add_argument("--charts-only", action="store_true",
                        help="Retrieve the broader moving-map images into the specified directory")
    args = parser.parse_args()
    if args.charts_only:
        flight_charts(args.output)
    else:
        capture(args.output, args.include_osm)
