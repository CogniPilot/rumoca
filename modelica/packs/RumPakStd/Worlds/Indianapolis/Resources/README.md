# Downtown Indianapolis

The surveyed area includes downtown, Virginia Avenue, Fountain Square, and the
surrounding residential and industrial streets. The source snapshots and bake
scripts in [Source](Source) reproduce the browser map, the two GLB detail
levels per tile, and the elevation tables used by the Modelica vehicle.

## Source data

Street centerlines and building footprints are provided by the City of
Indianapolis and Marion County through IndyGIS.
[Street centerlines](https://gis.indy.gov/server/rest/services/OpenData/OpenData_Transportation/MapServer/13) ·
[Building footprints](https://gis.indy.gov/server/rest/services/OpenData/OpenData_Boundaries/FeatureServer/12)

Terrain elevations come from the USGS 3D Elevation Program.
[USGS 3DEP](https://www.usgs.gov/3d-elevation-program)

All simulation coordinates are in metres relative to NAD83 UTM zone 16N
(EPSG:26916), with origin easting 572265, northing 4402241, and elevation
215 m on the DEM's vertical datum. Building heights and façades are estimated
from footprint size and location. The fuel station and some landmarks are
authored scenery. The Bates Street pilot uses a separate generated deck above I-65.
The authored approach and deck heights are estimates. The lower carriageway
uses the elevation grid. The bridge and lower road have independent tire
contact, while pier and underside collisions remain future work. Other ramps
and overpasses follow the ground surface until they receive their own profiles.

The first aerial ground tile uses CC0 orthoimagery from the Indiana Geographic
Information Office. The source JPEG, capture bounds, and attribution are kept
with the [road deck input](Source/road-deck.json).
[Indiana orthoimagery](https://registry.opendata.aws/in-imagery/)

## Rebuild

From this directory, use Python with NumPy, Pillow, and Shapely 2.1 or newer.

```sh
python3 Source/bake.py Source Visualization ../TerrainData.mo
```

To refresh the geographic inputs, run the downloader and compress the JSON
layers before baking. The checked-in snapshots support offline rebuilds.

```sh
python3 Source/download.py Source
gzip -nf Source/roads.json Source/buildings.json
```

The spawn coordinates are declared in [model.json](../model.json). The bake
adds the corresponding ground elevations to the streamed tile index. The
Modelica drive defaults to Washington Street when launched without overrides.

## SLAM recording

Open **SLAM recording** in the simulator to record front-mounted RGB and depth.
The downloaded TAR contains PNG images, matching little-endian uint16
depth frames in millimetres, camera intrinsics, and timestamped camera-to-world
ground-truth poses. Depth is measured along the optical axis. A zero depth
sample indicates no return. The renderer targets 10 samples per simulation
second, and each frame carries its actual simulation timestamp.
