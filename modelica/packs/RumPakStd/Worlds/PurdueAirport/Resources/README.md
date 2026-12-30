# Purdue University Airport scenery

The scenery covers a 24 × 20 km area around KLAF, including Lafayette, West Lafayette, the Purdue campus, the Wabash River valley, and both extended runway 10/28 approaches. Select **Purdue University Airport** in Model Explorer and choose **Lafayette region** in the camera menu for an overview. The most detailed imagery and hand-modeled buildings surround the airport. The camera streams regional building and tree meshes in 3 km tiles with separate close and distant geometry.

## Runways and airfield

| Runway | Surveyed dimensions | Pavement | Marking pattern |
| --- | --- | --- | --- |
| 10/28 | 6,600 × 150 ft | Grooved asphalt | Precision instrument |
| 05/23 | 4,225 × 100 ft | Asphalt | Basic, with a 323 ft displaced threshold on runway 23 |

Runway lengths, widths, pavement, survey endpoints, threshold displacement, and marking classes are from the FAA's December 24, 2026 NASR files `APT_RWY.csv` and `APT_RWY_END.csv`. The airport diagram effective on that date identifies the taxiways, apron system, tower, and aeronautical facilities. The scenery uses three-dimensional pavement and runway paint over the common terrain. Taxiways, apron outlines, and parking details are visible in the aerial texture. White runway markings, yellow blast-pad chevrons, and the runway 10 land-and-hold-short marking use FAA marking dimensions. [NASR subscription](https://www.faa.gov/air_traffic/flight_info/aeronav/aero_data/NASR_Subscription/2026-12-24/), [FAA airport diagram](https://aeronav.faa.gov/d-tpp/2613/00220ad.pdf), [FAA marking standards](https://www.faa.gov/airports/resources/advisory_circulars/index.cfm/go/document.current/documentNumber/150_5340-1)

## Buildings, vegetation, and terrain

- The 33 airport building blocks are original modeling based on roof traces in July 22, 2025 USDA NAIP imagery, including the Amelia Earhart Terminal, the historic terminal, both groups of hangars, the tower, and the technology and service buildings. A 2025 Indiana stereo surface model supplies approximate heights where the roof measurements are consistent. Roof slopes, doors, glazing, trim, and the remaining heights are modeled approximations. The new terminal opened in August 2025. [USDA NAIP](https://naip-usdaonline.hub.arcgis.com/), [Indiana stereo surface model](https://di-ingov.img.arcgis.com/arcgis/rest/services/DynamicWebMercator/Indiana_2025_LeafOn_DSM/ImageServer), [Purdue terminal map](https://www.purdue.edu/airport/wp-content/uploads/2024/03/PurdueUniversityAirport-accessible-Map-031324.pdf), [opening date](https://www.purdue.edu/operations/blog/2026/09/24/purdue-university-airport-earns-regional-award-for-amelia-earhart-terminal/)
- [Layout.mo](../Layout.mo) holds those building boxes in local east, north, up metres relative to the airport datum. Both the Blender exporter and the shared Modelica EarthWorld obstacles use the same rows. The collision footprint of a pitched roof is a conservative bounding box.
- The shared [elevation grid](../TerrainData.mo) comes from the Indiana 2016–2020 bare-earth USGS 3DEP DEM. The 100 m near-airport grid joins the surrounding terrain at common vertices, with 400 m spacing along each axis outside the near-airport bounds. The survey tables retain the original samples and obstacle elevations. [Terrain.mo](../Terrain.mo) fits a continuous surface through the four [published runway end elevations](https://www.airnav.com/airport/KLAF) and places obstacles on the resulting triangles. The standalone Blender exporter reads those same end elevations and applies the same grade and triangle interpolation. Fine-scale pavement grade and drainage features are approximated at the local grid resolution. [Indiana 3DEP service](https://di-ingov.img.arcgis.com/arcgis/rest/services/DynamicWebMercator/Indiana_2016_2020_DEM/ImageServer)
- The regional scenery uses 42,500 building footprints and 5,972 mapped trees from the December 24, 2026 Geofabrik extract. Building tags and the 2025 Indiana surface model set approximate heights. The bake generates roofs and façades and places 71,089 additional crowns from measured vegetation. The viewer passes up to 16 nearby regional building boxes to the physics worker in addition to the 33 fixed airport boxes. Trees are visual. [OpenStreetMap copyright](https://www.openstreetmap.org/copyright), [Geofabrik Indiana](https://download.geofabrik.de/north-america/us/indiana.html), [USDA imagery service](https://apps.geo.fpac.usda.gov/geo-imagery/rest/services/naip/conus_naip/ImageServer)

## Moving map

The cockpit and overhead maps use the local 24 × 20 km survey for close views.
Two broader [USDA NAIP mosaics](https://apps.geo.fpac.usda.gov/geo-imagery/rest/services/naip/conus_naip/ImageServer)
cover 144 × 144 km and 640 × 640 km around KLAF. They use the service's
natural-color overviews, which combine imagery from different years.
Transparent areas over the Great Lakes show the chart water color.
[GUI.Charts](../../../GUI.mo) declares the bounds in east and north metres.
These images extend map coverage only. The terrain and building survey remain local.

To refresh the wide images, run `python3 Source/snapshot.py --charts-only OUTPUT`
from this directory with Pillow installed. Use an empty output directory, verify
that the local chart and roads line up, then copy `lafayette.jpg` and
`midwest.png` into `Visualization`. Keep the checked-in images for reproducible
offline builds since the USDA updates these overviews.

## Source files and licenses

The near-airport imagery uses the public-domain USDA NAIP tiles `m_4008633_sw_16_060_20250722` and `m_4008633_se_16_060_20250722`. The regional mosaic uses 2025 imagery from the same USDA service, cropped to the local grid at about 5.9 m per pixel. The projected JPEGs are in [Source](Source). The USGS 3DEP grid and Indiana Geographic Information Office surface data are open data. Airfield geometry and authored code use the repository's license. The [extracted OpenStreetMap building database](Source/openstreetmap-buildings.json.gz) is separately available under [ODbL 1.0](https://opendatacommons.org/licenses/odbl/1-0/). The [shoreline triangles](Source/openstreetmap-water.json.gz) and their copy in the regional tile manifest also use ODbL 1.0. The exported GLB is a Produced Work and retains the OpenStreetMap attribution. [USDA NAIP coverage](https://www.fpacbc.usda.gov/geospatial-services/customer-services/national-agriculture-imagery-program-naip-coverage-map)

Rebuild the GLB from the checked-in imagery, layout, terrain, and building extract with Blender 5.1 or a compatible glTF exporter.

```sh
blender --background --python-exit-code 1 --python Resources/build-airport.py -- --preview --regional-tiles
```

To update the source data, run `Resources/Source/snapshot.py --include-osm` with Pillow and osmium-tool installed. It retrieves the FAA survey, the Indiana elevation rasters, the NAIP crops, and the OSM extract. Run `Resources/Source/build-layout.py` with Pillow and Shapely 2.1 or later installed to project the snapshot into the Modelica tables and regional scenery data. Recheck the imagery vintage and footprint traces before changing the pinned imagery.

[Flight.mo](../Flight.mo) uses the shared Render system. The default scenario
starts on Runway 10. The ILS practice start begins three nautical miles from
the threshold on a geometric 3° glidepath with a 53 ft threshold crossing
height. The visual terrain beyond the imagery extends the boundary elevations
used by the terrain model. [FAA ILS or LOC Runway 10 chart](https://www.faa.gov/aero_docs/dtpp/2612/00220IL10.PDF)

The shared Modelica `Simulation.Systems.SurfaceContacts` system provides the
airframe contact witnesses from terrain and airport building boxes. The F-16
uses them for impact forces and damage. Its gear uses the same batched terrain
heights for the wheel forces. **Controls → Physics view** draws the actual
airframe probes, wheel contact spheres, and building colliders.

[Flight.mo](../Flight.mo) uses only the [F-16 plant](../../../Entities/F16/F16.mo),
which integrates rotation on SO(3). It offers direct controls, SAS, and
heading/altitude hold. The separate Euler model is a Stevens and Lewis benchmark.
The browser runway start has engine cutoff and parking brake engaged.
**E** toggles the engine and **B** toggles the parking brake. Hold **Space**
or **Brake** on touch to extend the speed brakes and brake loaded main wheels.
**A/D** command rudder and steer a loaded nosewheel at low speed. Hold
**Shift** with arrows for pitch and roll trim or **A/D** for yaw trim.
**Shift+Home** clears trim. **P** pauses, **V** changes cameras and **I**
switches the right display between map and ILS. **J** toggles the flashlight.
The IR display uses a green forward-camera image as a visual approximation.

The Modelica terrain uses surveyed runway rectangles and approximate taxiway
and apron boundaries. Outside those strips, the rolling resistance coefficient
rises from 0.018 to 0.12. The viewer samples the scenery's water triangles
under the aircraft and each wheel before each step. A loaded wheel entering
water or a low fuselage contact latches a ditch event. The viewer respawns
after three seconds. Standalone FMU hosts must provide the four `overWater`
inputs for water detection.

On a clean checkout, run `cargo run --locked -p rumoca-lab-codegen` at the
repository root to build the viewer projections used for shoreline contact.
Run `node packages/lab/check-f16-contact.mjs RUNTIME_DIRECTORY` on each built
runtime to exercise coasting, full steering, braking, water contact and
independent surface damage. `check-f16-flight.mjs` checks an engine-out glide
and an idle glide. Neither test certifies real aircraft performance.

Tower recordings use the [Kokoro 82M](https://huggingface.co/hexgrad/Kokoro-82M)
voices `am_adam` and `af_sarah` for the pilot and `am_michael` and `af_alloy` for the tower. The Instruments panel selects each voice independently. The radio bed uses Kresiek The Furry's CC0
recording [Radio Noise 1](https://opengameart.org/content/radio-noise-1).
The mixed recordings are distributed as Opus.
