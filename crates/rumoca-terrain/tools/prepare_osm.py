# SPDX-License-Identifier: Apache-2.0
"""Prepare the OpenStreetMap inputs for the Tapawingo to KLAF survey."""

import argparse
import json
import os
import subprocess
import xml.etree.ElementTree as ET
from pathlib import Path

OSMIUM = os.environ.get("OSMIUM", "osmium")
# preview::region::sample() in WGS84 longitude and latitude.
BBOX = (-86.971651873, 40.394317701, -86.885413606, 40.427149336)
CREDITS = "https://www.openstreetmap.org/copyright"


def write(path, data):
    text = json.dumps(data, ensure_ascii=False, separators=(",", ":"))
    path.write_bytes(text.encode("utf-8"))


def element(row):
    record = dict(
        type=row.tag,
        id=int(row.attrib["id"]),
        version=int(row.attrib["version"]),
        timestamp=row.attrib["timestamp"],
    )
    if row.tag == "node":
        record.update(lat=float(row.attrib["lat"]), lon=float(row.attrib["lon"]))
    elif row.tag == "way":
        record["nodes"] = [int(child.attrib["ref"]) for child in row.findall("nd")]
    elif row.tag == "relation":
        record["members"] = [
            dict(type=m.attrib["type"], ref=int(m.attrib["ref"]), role=m.get("role", ""))
            for m in row.findall("member")
        ]
    tags = {t.attrib["k"]: t.attrib["v"] for t in row.findall("tag")}
    if tags:
        record["tags"] = tags
    return record


def snapshots(osm, dest, timestamp):
    """Keep OSM identities for labels and give roads an Overpass out geom view."""
    root = ET.fromstring(subprocess.check_output([OSMIUM, "cat", "-f", "osm", osm]))
    nodes, elements, ways = {}, [], []
    for row in root:
        if row.tag not in ("node", "way", "relation"):
            continue
        record = element(row)
        elements.append(record)
        if row.tag == "node":
            nodes[record["id"]] = dict(lat=record["lat"], lon=record["lon"])
        elif row.tag == "way" and "tags" in record:
            ways.append(dict(
                type="way",
                id=record["id"],
                nodes=record["nodes"],
                geometry=[nodes[i] for i in record["nodes"]],
                tags=record["tags"],
            ))
    generator = root.attrib["generator"]
    credits = "OpenStreetMap and contributors"
    write(dest / "raw.json", dict(
        version="0.6",
        generator=generator,
        copyright=credits,
        attribution=CREDITS,
        license="https://opendatacommons.org/licenses/odbl/1-0/",
        bounds=dict(zip(["minlon", "minlat", "maxlon", "maxlat"], BBOX)),
        elements=elements,
    ))
    write(dest / "map.geo.json", dict(
        version=0.6,
        generator=generator,
        osm3s=dict(timestamp_osm_base=timestamp, copyright=credits, url=CREDITS),
        elements=ways,
    ))


def layers(shapes, dest):
    """Keep the polygons of closed ways without duplicate outline paths."""
    groups = {key: [] for key in ("buildings", "aeroways", "water")}
    for feature in json.loads(shapes.read_bytes())["features"]:
        tags = feature["properties"]
        geometry = feature["geometry"]
        kind, coords = geometry["type"], geometry["coordinates"]
        if kind == "MultiPolygon" and "building" in tags:
            groups["buildings"].append(feature)
        if kind == "LineString" and coords[0] == coords[-1]:
            continue
        if "aeroway" in tags:
            groups["aeroways"].append(feature)
        if tags.get("natural") == "water" or "waterway" in tags:
            groups["water"].append(feature)
    for layer, features in groups.items():
        if not features:
            raise ValueError(f"No {layer} in the Tapawingo region")
        write(dest / (layer + ".geojson"), dict(type="FeatureCollection", features=features))


def extract(source, dest):
    dest.mkdir(exist_ok=True, parents=True)
    osm, shapes = dest / "route.osm.pbf", dest / "route.geojson"
    timestamp = subprocess.check_output(
        [OSMIUM, "fileinfo", "-g", "header.option.osmosis_replication_timestamp", source],
        text=True,
    ).strip()
    bbox = "--bbox=" + ",".join(map(str, BBOX))
    subprocess.run([OSMIUM, "extract", "-s", "smart", bbox, source, "-o", osm, "-O"], check=True)
    subprocess.run([OSMIUM, "check-refs", osm], check=True)
    subprocess.run([OSMIUM, "export", "-u", "type_id", osm, "-o", shapes, "-O"], check=True)
    snapshots(osm, dest, timestamp)
    layers(shapes, dest)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path, help="Geofabrik Indiana .osm.pbf snapshot")
    parser.add_argument("destination", type=Path, help="Directory for preview --region")
    args = parser.parse_args()
    extract(args.source, args.destination)
