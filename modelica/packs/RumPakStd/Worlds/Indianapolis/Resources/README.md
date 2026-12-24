# Downtown Indianapolis

The surveyed area spans roughly 10.7 by 7.6 km from the west side and White
River through downtown to Fountain Square and beyond the North Split. The source snapshots and bake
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
authored scenery.

## Grade-separated roads

Bates Street, Fletcher Avenue, and Virginia Avenue cross above the interstate.
The modeled section of I-65 north of Washington Street carries traffic above
New York, Vermont, and Michigan streets. Bridge spans, retaining slopes, and
piers are baked into both GLB detail levels. The same road triangles produce
the spatially indexed Modelica tire-contact table. The wheel can select a
reachable deck while a vehicle on the lower street continues below it.

The [road deck source](Source/road-deck.json) stores ordered IndyGIS centerline
IDs, widths, and estimated elevations in the local datum. Null approach
heights come from the terrain at the join. Pier obstacle boxes come from
the bake. Rail and underside contact and a complete signed interstate
entrance and exit loop remain future work.
[INDOT bridge improvements](https://www.in.gov/indot/about-indot/central-office/welcome-to-the-greenfield-district/greenfield-district-current-projects/virginia-and-fletcher-ave.-bridge-improvements-over-i-65i-70-in-indianapolis)
· [North Split system study](https://northsplit.com/wp-content/uploads/2020/12/System-Level-Analysis-File.pdf#page=24)

### Author another corridor

1. Review aerial and oblique reference views to establish which roads continue
   underneath, where the fill ends, and which approaches connect. Google Earth
   can provide visual context. The bake uses IndyGIS, public elevation data,
   and original geometry.
2. Match those crossings to ordered centerline IDs. Document the source of
   each deck height or mark it as an estimate. Keep the lower road in the
   terrain bake and put the upper road's profile and fill ranges in the deck
   source.
3. Rebuild the visual tiles and Modelica data using the command below. Add
   spawns on both levels and drive through the crossing at the same plan
   position. Inspect the GLBs on each side of a tile boundary and through a
   near/far transition.
4. Record the routes in the
   [crossing check](../../../../../../packages/sim/check-indianapolis-crossing.mjs)
   so the compiled simulator checks both levels on future builds.

The first aerial ground tile uses CC0 orthoimagery from the Indiana Geographic
Information Office. The source JPEG, capture bounds, and attribution are kept
with the [road deck input](Source/road-deck.json).
[Indiana orthoimagery](https://registry.opendata.aws/in-imagery/)

## Water

The Central Canal and pond outlines are from the City of Indianapolis and
Marion County through [IndyGIS Hydro](https://gis.indy.gov/server/rest/services/OpenData/OpenData_Hydro/MapServer).
The portion of Pleasant Run inside the terrain is from the
[IndianaMap National Hydrography Dataset](https://gisdata.in.gov/server/rest/services/Hosted/NHD_Local_Resolution_RO/FeatureServer/2).
The [water snapshot](Source/water.json) records the projected polygons and
surface elevations estimated from the
[Indiana 2016–2020 1 m elevation model](https://www.in.gov/gis/geoinsights/posts/how-to-access-indianas-imagery-and-elevation-raster-datasets/).
The wider extent includes White River, Eagle Creek, and Fall Creek polygons
from IndyGIS, with water levels estimated from the 3DEP grid. Water and banks
are baked into both tile detail levels. The browser shades bounded water with
ocean sky reflections and wind ripples. Road crossings keep their authored
surface elevations. The **Central Canal** camera shows the canal from above.

## Street-level materials

The near tiles use measured-scale asphalt, paving, and bridge concrete
with glTF normal, roughness, and occlusion maps. Grass adds broad variation
across the terrain with the same color treatment in both detail levels. The facade
bake makes separate storefronts, masonry, siding, warehouse panels, and
glazed towers from the inferred building types. The window glass color and
surface response are baked into shared atlases. Complex buildings keep mapped outlines and estimated heights. Rectangular
residential footprints reuse six siding or brick house prototypes with flat,
gable, and hip roofs. Far houses keep their roof silhouettes and drop door
and trim geometry. Near urban façades reuse a window assembly from the
City world, sourced from Quaternius Downtown City MegaKit.
[Quaternius Downtown City MegaKit (CC0)](https://quaternius.com/packs/downtowncitymegakit.html)

The tree bake uses three original broadleaf silhouettes with bark and
alpha-cut leaves. Each near tile instances the silhouettes through
[EXT_mesh_gpu_instancing](https://github.com/KhronosGroup/glTF/tree/main/extensions/2.0/Vendor/EXT_mesh_gpu_instancing).
The far tiles keep simple solid materials and omit the detailed vegetation.
An Indianapolis daylight profile specifies color, sun direction, haze, and
shadow coverage. The Three.js renderer updates the local sun shadow when
the car moves or a tile changes.

The photographed source maps listed below are CC0 assets from Poly Haven.
The [material source directory](Source/materials) also holds the original
verge grass and bridge concrete color maps used to derive the surface relief.

| Input | Attribution |
| --- | --- |
| Asphalt | [Asphalt 01](https://polyhaven.com/a/asphalt_01) by Charlotte Baglioni and Dario Barresi |
| Pavers | [Concrete Pavement](https://polyhaven.com/a/concrete_pavement) by Charlotte Baglioni |
| Masonry | [Brick Wall 02](https://polyhaven.com/a/brick_wall_02) by Dimitrios Savva |
| Bark and leaf maps | [Tree Small 02](https://polyhaven.com/a/tree_small_02) by Rico Cilliers |

## Rebuild

From this directory, use Python with NumPy, Pillow, and Shapely 2.1 or newer.

```sh
python3 Source/bake.py Source Visualization ../TerrainData.mo
```

The default appearance seed is zero. Pass `--appearance-seed 42` to the bake
to produce a repeatable variant. The seed changes house style, roof,
orientation of the entry details, and window placement. Survey coordinates,
building height estimates, and vehicle collision boxes are independent of
the seed. The tile manifest records the chosen seed.

To refresh the geographic inputs, run the downloader. The pinned downtown
inputs retain the verified road profiles and the terrain at their joins.
The checked-in snapshots support offline rebuilds.

```sh
python3 Source/download.py Source
```

To refresh only the water outlines with the existing terrain extent, run
`python3 Source/download.py Source --water-only`.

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
