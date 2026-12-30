# Rumoca Terrain

[NeuralEarth](NEURALWORLD.md) upscales open map and elevation data into
3D scenery at multiple levels of detail in real time. In a geographic Lab
build, open **Worlds → NeuralEarth** and choose an airport and runway, a
place or coordinates. Press **M** during the flight for a moving map.

## Run a prepared geographic site

Start with a Lab build containing NeuralEarth sessions, the trained district
model, surface textures and the matching WebAssembly builder. Stage a fresh
directory and serve it with the terrain executable from the same build.

```sh
tools=crates/rumoca-terrain/tools
python3 "$tools/geographic_site.py" "$web_root" "$geographic_site"
python3 "$tools/neural_earth.py" --site "$geographic_site" --cache "$cache" \
  --terrain "$terrain_bin" --port 48632
```

Open [Worlds](http://127.0.0.1:48632/library/?sim=1#worlds). The host
fetches missing source tiles and keeps a disk cache. The geographic site
omits the individual survey maps and the worlds listed in NeuralEarth’s
`replaces` metadata. A static site has no terrain service.

## Reference surveys

The following commands build the local reference datasets used for
renderer comparisons and replay. The Indiana pack includes Lafayette and
Indianapolis. Bear Lake and Golden Gate have separate local survey origins.

## Build and verify

Use Rust, pkg-config, PROJ 9.6.2 or newer with its coordinate database, and
the Rumoca CLI from this checkout. On Nix, enter `nix develop .#terrain`.
From the repository root, run

```sh
cargo build --release -p rumoca --bin rumoca
export RUMOCA="$PWD/target/release/rumoca"
cache="$PWD/target/terrain-inputs"
out="$PWD/target/terrain-pilot"
cargo terrain evaluate --cache "$cache"
id=$(cargo terrain build --cache "$cache" --out "$out")
cargo terrain verify --out "$out" "$id"
```

If Cargo places the executable elsewhere, set `RUMOCA` to its absolute
path. The build script compiles
[RoofProfile.Sample and RoofProfile.Predict](../../modelica/Rumoca/Rendering/RoofProfile.mo)
through the Rust ODE target in Cargo's output directory. The first projection
provides the training derivatives. The second projects just the two height
channels for building generation. The first run
downloads about 700 MB of imagery and laser surveys. Building the pack also
fetches road data. Keep the input cache to replay the same source snapshots.
The services can change between downloads.

The build command prints a SHA-256 ID on standard output and progress on
standard error. Preserve `<id>.json` and its `objects/` directory together.
Verify the ID from the mission before using the data. Verification hashes
the manifest and every object and checks all tile coordinates. Different
compiler, dependency or input versions may produce different IDs. Publish
a new ID for a changed pack and keep old missions pinned to their own IDs.

## Build the Tapawingo to KLAF region

The survey spans roughly 7.31 km east to west and 3.65 km north to south.
The Tapawingo riverfront occupies the northeast square. The seven adjoining
squares use the same frame, elevation datum and vehicle session. The
[regional pipeline and measurements](NEURALWORLD.md#tapawingo-to-purdue-university-airport)
describe which inputs the players need.

### Prepare OpenStreetMap inputs

Use Python 3, jq and osmium-tool. The reference run used Python 3.13 and
osmium-tool 1.19.1. The [preparation script](tools/prepare_osm.py) reads a
local [Geofabrik Indiana extract](https://download.geofabrik.de/north-america/us/indiana.html).
The example pins the OpenStreetMap snapshot at 2026-12-24T21:21:14Z.
Keep the PBF locally because the provider rotates daily extracts. A newer
PBF creates a different survey. Use a separate cache directory for each
snapshot. Set `OSMIUM` if the executable is outside your search path.

```sh
region="$cache/tapawingo-261224"
mkdir -p "$region"
pbf="$region/indiana.osm.pbf"
curl --fail --location --output "$pbf" \
  https://download.geofabrik.de/north-america/us/indiana/indiana-261224.osm.pbf
sha=8953034ce9d0e235b69afb20fe42641a15380eb81d5da50251c6cef4b19e6480
printf '%s  %s\n' "$sha" "$pbf" | sha256sum --check - &&
  python3 crates/rumoca-terrain/tools/prepare_osm.py "$pbf" "$region"
```

The script extracts the region with complete ways and checks all way node
references. `raw.json` retains map objects for label matching. `map.geo.json`
preserves node identities, tags and coordinates for the road graph. The
regional builder reads `buildings.geojson`, `aeroways.geojson` and
`water.geojson`. Keep `route.geojson` for railway and station features.
`route.osm.pbf` is the intermediate extract.

### Export the preview

Use the verified model from [Build and verify](#build-and-verify). If you
already have a verified Tapawingo pack, set `out` and `river_id` to its
store and ID, then start at the preview command. Keep the road and label
snapshots consistent with the pack.

```sh
weights="$out/objects/$(jq -r .model "$out/$id.json")"
river_id=$(cargo terrain build --cache "$cache" --out "$out" --tapawingo \
  --weights "$weights" --roads-snapshot "$region/map.geo.json" \
  --labels-snapshot "$region/raw.json")
cargo terrain verify --out "$out" "$river_id"
```

Use a fresh destination to avoid mixing outputs of different runs.

```sh
river="$PWD/target/tapawingo-261224"
cargo terrain preview --out "$out" --destination "$river" \
  --region "$region" "$river_id"
```

On first use this downloads the Indiana DEM and orthophoto windows into
`$region/region/`. Archive those GeoTIFFs alongside the map files. The
source pack ID covers the central survey. Additional inputs are consumed
during preview, so compare the installed terrain ID for regional replays.
Omitting `--region` in a fresh destination exports the riverfront alone
without the `airfield` start. Other survey packs ignore this option.

### Install in Rumoca Lab

Set `lab_root` to a writable Lab source checkout and `web_root` to a
staged Lab site containing `library/catalog.json` and `sim/earth-sites.json`.
The installer writes Modelica packages and registry entries under
`modelica/packs/RumPakCities` and updates the staged site. Pass the
preview **directory containing sites.json** as `--assets`. To install for
native use only, run `cargo terrain lab --assets "$river" --root "$lab_root"`
and skip the browser build.

For a paired installation, build the browser generator from the same source
revision as the preview. Use the wasm32-unknown-unknown Rust target,
wasm-bindgen CLI 0.2.130 and Node 24 for verification.

```sh
export CARGO_TARGET_DIR="${CARGO_TARGET_DIR:-$PWD/target}"
export RUMOCA_TERRAIN_RUNTIME="$CARGO_TARGET_DIR/district-runtime"
cargo build --locked --release --target wasm32-unknown-unknown --lib \
  --manifest-path crates/rumoca-terrain/Cargo.toml
wasm-bindgen --target web --no-typescript --out-name city_builder \
  --out-dir "$RUMOCA_TERRAIN_RUNTIME" \
  "$CARGO_TARGET_DIR/wasm32-unknown-unknown/release/rumoca_terrain.wasm"
node crates/rumoca-terrain/tests/district-parity.mjs \
  "$river/tapawingo" "$RUMOCA_TERRAIN_RUNTIME" --measure
cargo terrain lab --assets "$river" --root "$lab_root" --site "$web_root"
node crates/rumoca-terrain/tests/survey-parity.mjs "$lab_root" "$web_root"
node crates/rumoca-terrain/tests/street-parity.mjs \
  "$river/tapawingo/streets.glb" "$river/tapawingo/street-tiles.json"
node crates/rumoca-terrain/tests/airport-stream.mjs "$web_root"
```

The street check compares every core triangle, winding, vertex attribute
and PBR map against the untiled core mesh. It checks cell ownership,
bounds, indices, hashes and material maps for all sectors, including the
regional roads which exist only in tiled form. The airport check follows
the park to runway route and back through the staged scheduler at low and
high altitude in two completion orders. It exercises selection, eviction
and reloading without requiring a GPU.

The optional `--measure` flag reports file sizes and median and 95th percentile
generation times for each level. It times the WebAssembly builder call in Node,
excluding network, decompression, model initialization and rendering. The
comparison compresses each reference GLB individually with Node's default
gzip settings. The published size uses the same WebAssembly compression as
`packages/lab/precompress-wasm.mjs`. The survey check accepts either stored
form and verifies the decoded module against the same terrain index.

### Fly the route

The installer supplies scene previews. Build playable RDD2 sessions for
the installed Modelica packages with the Lab session builder. Regenerate
those sessions after changing terrain or contact data.

With the site running and Playwright Chromium available, run
`node packages/lab/check-tree-motion.mjs http://localhost:8080/sim/`
using the address of the installed player. The check renders the generated
tree material in WebGL2. It compares all 17 coverage steps in colour and
depth and measures displacement at the root, mid-stem and crown as the
observer moves out of wind animation range.

Start `TapawingoSurvey` with the RDD2 at `park` or `airfield`. Each outlying
ground patch or building district uses one compressed recipe for both levels.
Each worker loads the shared model and generator once. Camera requests select
geometry independently of the collision boxes. The offline preview retains
both reference meshes. Fresh Lab installs omit those meshes on both platforms.
The native builder runs on Bevy's background task pool. It compiles the
Modelica rules at build time and needs no survey tools at run time. Both
players check model and decoded recipe hashes.

The native catalog registers scene, chart and actor asset paths when it opens.
Bevy reads the selected files on its I/O pool. Each survey has its own texture
directory, so tiles in different regions can safely reference the same relative
image name. Only the requested tile layers get temporary mesh files. The
catalog still reads metadata, collision data and traffic routes up front.

To compare native output against both reference levels in reverse tile order,
run the following after installing the corridor.

```sh
export RUMOCA_TERRAIN_TILES="$lab_root/modelica/packs/RumPakCities/Worlds/TapawingoSurvey/Resources/Visualization"
export RUMOCA_TERRAIN_REFERENCE="$river/tapawingo"
cargo test --locked --manifest-path crates/rumoca-lab-bevy/Cargo.toml \
  --features desktop --bin rumoca-lab-bevy native_districts_match_offline_meshes \
  -- --ignored --nocapture
```

With the matching vehicle sessions installed, start the native player with
the same catalog and vehicle image as the browser.

```sh
cargo lab-bevy --root "$lab_root" --assets "$web_root/sim/assets" \
  --rumoca "$RUMOCA" --sessions "$web_root/sim/sessions" \
  --world TapawingoSurvey --spawn park --entity Rdd2
```

Use `--spawn airfield` to start above runway 10. The browser and native player
use the same Modelica distance thresholds and queue budget. A ready shell
stays visible until its replacement and dependencies finish loading.

To watch the same pedestrians and cars in both hosts, add
`--traffic-host 127.0.0.1:48632` to the native launch and
[connect an observer](REPLAY.md#watch-the-same-streets-live).

To replay the same weather, export a pinned weather file from Lab and pass
its path to the native player with `--weather-file`. For the browser, serve
the file from the same origin and append `&weatherFile=weather-replay.json`
to the simulation URL if the file is in `sim/`. Use matching quick wind
and condition settings in both players. The sample file at
`crates/rumoca-lab-bevy/tests/weather-replay.json` changes the wind after
10 simulated seconds, starts rain at 20 seconds, reduces it at 30 seconds
and stops it at 45 seconds. Resetting the simulation replays the timeline.

The paired installer writes one identical tile index to both catalogs.
Its SHA-256 is `preview.terrainId`. Pass that value as `terrainId` in the
browser query or `--terrain-id` with `--world` on the native command line
to reject a different snapshot. The index covers the Modelica terrain data,
contact data, shoreline, ordered static layers, activity tracks, street
actor models and, when present, the WASM binary, model weights and
per-district recipes. Both loaders verify the decoded file bytes before
parsing each mesh. Older indexes without `layers` or `actors` omit the
corresponding checks.
This identifier differs from the source pack ID. Also pin the Lab build,
external textures, vehicle sessions and simulation clock
for shared replays. The survey parity test compares the index, layers,
recipes and contact coordinates against the native export. See also
[the activity checks](REPLAY.md).

## Fly under Golden Gate

Save an Overpass JSON response for the query below as `$buildings`.
Keep this snapshot and the cached imagery and elevation tiles for replay.

```overpass
[out:json][timeout:25];
way["building"]["height"](37.765,-122.45,37.81,-122.38);
out geom;
```

```sh
bay="$PWD/target/golden-gate"
cargo terrain golden-gate --cache "$cache/bay" --destination "$bay" \
  --buildings "$buildings"
cargo terrain lab --assets "$bay" --root "$lab_root" --site "$web_root"
```

`GoldenGateSurvey` offers the F-16 starts `pacific` and `bay`. Both launch
airborne on the span centreline. The skyline uses public building footprints,
mapped heights and place tags. The bridge has a separate Modelica suspension
model and collision geometry.

## Fly over Bear Lake

The mountain survey has two Rdd2 starts, `lake` and `overlook`. Generate the
assets in a separate directory, then install them into a Lab preview root
that contains the matching Modelica packages.

```sh
mountains="$PWD/target/bear-lake"
cargo terrain bear-lake --cache "$cache" --destination "$mountains"
cargo terrain lab --assets "$mountains" --root "$lab_root" --site "$web_root"
```

Omit `--site` for a native-only preview. The 4,096 m survey uses
[USGS and USDA NAIP imagery](https://imagery.nationalmap.gov/arcgis/rest/services/USGSNAIPImagery/ImageServer)
and [Mapzen Terrain Tiles](https://registry.opendata.aws/terrain-tiles/)
with USGS elevations. Regional terrain extends 16 km from the centre.
[OpenStreetMap contributors](https://www.openstreetmap.org/copyright)
supply lake outlines under ODbL 1.0. The
[alpine model](../../modelica/Rumoca/Rendering/AlpineSurvey.mo) estimates
tree species and size from imagery, slope and elevation. The shoreline
mask shapes the lake bed and excludes trees near the water. Keep the input
cache to reproduce the survey as imagery and map data change.

## Generate buildings on demand

A level 2 or 3 tile in a newly built manifest also has a `recipe` object key.
A client can fetch that object and the shared `model` once, keeping both in
the local `objects/` directory. Given the pinned mission manifest, the
following example uses jq to select one detailed tile.

```sh
recipe=$(jq -r '.regions[0].tiles[] | select(.level == 3 and .x == 4 and .y == 4) | .recipe' "$out/$id.json")
cargo terrain tile --out "$out" --destination "$out/buildings.glb" "$recipe"
```

The command checks both object hashes and writes an uncompressed GLB in
site coordinates. It runs the generated Modelica height predictor on the
recipe's 16 optical and plan features per footprint. Placement uses the
stored foundation elevation, street point, outline and courtyards. Parcel
seeds and district colours are shared between levels. The recipe hash also
pins the generator version, model, region, tile coordinates and inputs in
canonical parcel order. Cache regenerated meshes by recipe key and builder
version. Compare bytes using the same compiler, dependencies and platform.

This alternative estimates each building from imagery and plan geometry.
No laser samples, original photos, trained labels or prebuilt GLBs are
needed for generation. The offline training and survey preparation still
use LiDAR, including for the foundation elevations. Use the static
`buildings` object when measured heights, roof setbacks or inferred
skybridges matter. Terrain, streets and trees remain separate layers.

## What the model learns

The comparison uses Lafayette for training and reserves Indianapolis for
evaluation. For each complete footprint the builder measures shape, roof
colour, contrast, gradients and surrounding shadows. It ignores previously
estimated heights. Interior LiDAR samples give approximate 90th and 15th
percentiles of height above bare earth. Mixed returns and sparse samples
are rejected. These percentiles are proxies, particularly under tree cover.

A footprint regression predicts log height and relative relief. A Modelica
network with 16 inputs, 8 hidden units and 2 outputs learns a residual.
The Modelica function computes the loss and weight derivatives. Rust applies
full-batch Adam and reports absolute errors in metres for the upper and
lower samples, in that order. A central difference test covers all 144
weight derivatives. This experiment follows the idea of inferring procedural
parameters in [Zhang et al.](https://doi.org/10.1145/3423422).

Both modes keep usable LiDAR measurements. For remaining buildings the
default uses the footprint regression. Pass `--optical` to `build` to enable
the experimental correction for these gaps. A better average can still hide
larger errors on a subset of roofs. The model does not infer facade materials,
street-level textures or species. Roof colours come from the orthophoto.
Wall colours, roof details and small equipment are procedural.

## Pack conventions

* The site bounds are west, south, east, north in EPSG:3857. Subtract the site
  centre and multiply by the site's scale for local east and north metres.
  Heights use NAVD88 metres. The fixed scale approximates these small regions.
* Each level from 0 through 3 uses a square grid of 2^level tiles per axis.
  Tile (0,0) is northwest. X increases east and Y increases south. Ground
  tiles are row-major 65 by 65 little-endian signed 32-bit centimetres with
  shared border vertices. Imagery is a 768 by 768 JPEG. A missing elevation
  can use the nearest finite sample within 32 grid cells. Larger voids fail.
* Levels 2 and 3 include gzip-compressed GLBs in site coordinates
  [east, elevation, −north]. The building centroid assigns the entire
  footprint to one tile. Nearby meshes use three-metre repeats of brick,
  asphalt shingles or metal with colour, tangent-space normal and metallic
  roughness maps. Use level 3 for the most detailed views.
* The separate footprint layer retains the source ID, local outline, holes,
  elevation, height, roof rise estimate and its source. Tree records contain
  [east, north, ground elevation, crown radius, height] in metres. Crown
  estimates can overhang streets. Trunks are screened against the road
  half-width plus 25 cm. Mapped road widths are approximate.
* The street layer keeps EPSG:3857 paths separate from the terrain. In
  Indianapolis the authored road decks include grade profiles and approaches.
  These are approximate driving surfaces. The pilot has no complete lane
  network, signal timing, or OpenDRIVE export.

## Landmark identity and ownership

`Rumoca.Rendering.Landmark` matches both the position and the Wikidata Q ID
of an OSM feature. If the Q ID is absent it uses the OSM area ID, twice the
way ID or twice the relation ID plus one. Changing a display name has no
effect. The catalog uses [Wikidata](https://www.wikidata.org/wiki/Wikidata:Licensing)
identifiers and coordinates (CC0) and [OpenStreetMap contributors](https://www.openstreetmap.org/copyright)
feature IDs, tags and alignment points (ODbL 1.0).

* [Tippecanoe County Courthouse](https://www.wikidata.org/wiki/Q7808868)
  uses the measured civic roof profile when available. The region's
  `landmarks` index references its owner tile at each LOD. The footprint
  centroid selects one owner even when the outline crosses a tile edge.
  Independent geometry and collision objects use SHA-256 keys. The same
  instance is already in the building batch, so do not draw both.
* [Golden Gate Bridge](https://www.wikidata.org/wiki/Q44440) uses a
  procedural suspension model. [OSM relation 451971](https://www.openstreetmap.org/relation/451971)
  supplies the elevation and identity, and two points from
  [way 537838948](https://www.openstreetmap.org/way/537838948) give the heading.
  Span, tower and cable dimensions approximate the [bridge district's design data](https://www.goldengate.org/bridge/history-research/statistics-data/design-construction-stats/).
  Deck and pier contact boxes are for simulation.
* [Statue of Liberty](https://www.wikidata.org/wiki/Q9202) is **pending geometry**.
  A reference alone leaves the ordinary scenery in place. A missing fine
  level can use a complete coarse variant. Without geometry or a collision
  proxy, keep the ordinary terrain. Verification rejects corrupt published
  objects.

## Data sources

* Indiana GIO [orthophotography](https://registry.opendata.aws/in-imagery/)
  and [LiDAR](https://registry.opendata.aws/in-elevation/), 2018 for Lafayette
  and 2016 for Indianapolis. The images are aircraft surveys. The pilot does
  not sample commercial satellite imagery.
* [OpenStreetMap contributors](https://www.openstreetmap.org/copyright)
  supply the Lafayette area map data under ODbL 1.0. The central surveys
  read the repository's archived OSM outlines. The regional extension uses
  the local extract above for footprints, roads, water and aeroways.
  Without `--roads-snapshot` the central builder caches Overpass queries
  under `<cache>/roads`. Without `--labels-snapshot` it skips POI matching.
* The extension samples the Indiana GIO [2016–2020 DEM](https://di-ingov.img.arcgis.com/arcgis/rest/services/DynamicWebMercator/Indiana_2016_2020_DEM/ImageServer)
  and [2018 imagery](https://di-ingov.img.arcgis.com/arcgis/rest/services/DynamicWebMercator/Indiana_2018_Imagery/ImageServer)
  at approximately 3 m and 1 m respectively during preview generation.
* Indianapolis streets and footprints from the City of Indianapolis and Marion
  County via [IndyGIS and the Indianapolis pack](../../modelica/packs/RumPakCities/Worlds/Indianapolis/Resources/README.md).

Retain dataset provenance and review the respective terms before distributing
the resulting data. The crate's Apache-2.0 license covers its source code.
