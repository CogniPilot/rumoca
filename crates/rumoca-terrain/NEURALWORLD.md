# NeuralWorld development targets

NeuralEarth is the geographic world in Rumoca Lab. It streams elevation
and mapped features around a moving vehicle. The goal is continuous travel
from high altitude down to a furnished room in both Lab and the native player.

## Geographic Lab host

The browser requests 4096 m ground cells and 1024 m scenery pages relative
to the selected origin. OpenStreetMap features from OpenMapTiles identify
street classes, bridges, paths, railways, buildings and vegetation. Coverage
and fidelity depend on the available source features and elevation samples.
A saved source snapshot and matching generator versions are necessary for
repeatable comparisons.

For vegetation, the live host reads small windows of the
[High Resolution Canopy Height Maps, version 2](https://registry.opendata.aws/dataforgood-fb-forestsv2/)
by Meta and World Resources Institute (WRI), 2026. Source imagery for
CHM © 2016 Vantor. Accessed December 30, 2026 under
[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The host
samples canopy height to estimate stem locations and tree sizes, then
excludes roads, buildings and other occupied surfaces. An observed clearing
suppresses estimated trees. Where measurements are unavailable the generator
uses map features and local planting rules.

`WorldTiles.FlightTravel` predicts a corridor from recent movement.
`WorldTiles.FlightDetail` controls high-detail work and separate memory
budgets for roads, buildings and crossing structures. The streaming layer
accounts for decoded images and geometry during fades. These limits cover
the tracked page payloads. The browser, render targets, vehicle, other
layers and pending downloads also use memory.

`RoadSurvey.MappedDeck` uses both abutments and sampled ground. Adjacent
pages share the endpoint terrain cells. The support placement checks for
lower carriageways before assigning each frame to a page. Sidewalks running
along a mapped vehicle bridge share that structure. Independent pedestrian
bridges use `RiverCrossing`. These are visual estimates of geometry.

`ParkingGarage` generates a shared two-way ramp and turning aprons. Its
end frames and ramp guards feed both the mesh and collision projections.
Light strips follow the underside of the next deck, leaving the open roof
and the last climb clear.

## Paired reference surveys

The native player and browser can replay installed regional surveys. The
native player still lacks the browser's live geographic tile service.

The Lab installer writes the same compact tile index to both hosts.
Each player checks it against the catalog and rejects a different requested
terrain ID. Both players verify decoded contact data, traffic tracks, street
actor meshes and static scene layers. The index includes the ordered layer
names and the digest of the generated Modelica terrain data used by the
simulation. A paired regional installation also pins the neural weights,
WebAssembly module and individual ground and building recipes. The terrain
ID belongs to this assembled index. The verified survey pack ID alone does
not identify the regional extension.

`WorldTiles.SunShadow` projects the sun angle, map coverage and selected
resolution into receiver offsets. Three.js consumes distances in metres
and normalized depth. Bevy accounts for the two-texel radius of its Gaussian
filter and measures bias in texel diagonals for each cascade. The low
graphics preset disables the sun shadow map.

Both hosts sample the distance from the main camera to the tree root for
the colour and shadow passes. The Modelica `SurfaceDetail.TreeMotion` model
keeps roots fixed and adds leaf flutter to branch motion. Wind response
tapers from 30 to 50 m. Between 50 and 80 m, `TreeDither` splits a 4 × 4
pixel pattern between branches and the distant crown. The two models use
complementary samples, including at the ends of the transition. A tree
with a single mesh keeps full coverage.

`Rumoca.Rendering.Turf` supplies the camera window, plant positions and
blade profiles for survey lawns. Each 3 m square has a 34 × 34 grid of
jittered roots. The grid is fixed in the survey frame. The shared sampler
projects each root onto the indexed lawn triangles and removes roots below
paving, roofs, water and interior floors. Reloading an unchanged surface
keeps its mesh. At most 25 patches are resident per camera. Both hosts
sample up to two new patches per frame, nearest first. These cosmetic
meshes require no extra tile files and do not affect collision or traffic.

`SurfaceDetail.BladeMotion` bends the blades in the local wind. Blades
retract into the grass texture with distance and snow cover, reaching zero
height at 6 m. The native and WebAssembly mesh comparison in
`scenery::turf::tests` uses a sloping plot and a driveway loaded in opposite
orders. Set `RUMOCA_LAB_SITE` to the assembled site's directory and include
ignored tests to run the browser comparison.

At launch, `WorldTiles.Launch` selects every tile under the vehicle, including
both sides of a seam, overlapping street sectors and nearby interior detail
at low altitude. Both players hold the simulation clock until this initial
area is ready. Later camera requests can load while the vehicle moves.

Both hosts use `WorldTiles.Travel` to look up to four seconds along the
ground track, capped at 200 m. It uses simulation time, holds the prediction
between samples and resets on discontinuities. The view and vehicle still
have priority. The ground and collision data outlive the visible roads.

`RoadSurvey.District` assigns each finished triangle to one 640 m cell
by its centroid. The exporter retains the original vertex attributes and
sets bounds from the whole triangles, including any overhang. A street
sector uses the same mesh at both distances. The Wabash footprint excludes
trees rooted in water. `TreeCanopy.Clearance` checks tree stems and crowns
against the pedestrian crossing and storefront structures before exporting
visuals and collision boxes. The same 96 sloping sections of the Myers Pedestrian
Bridge define the visible deck and the upper surface in the Modelica
height query. A vehicle below the deck can still query the riverbed.

For inland water the installer copies just the flowing-water triangles from
the shared river or lake mesh into the survey's Modelica terrain data.
`World.waterClearance` interpolates their elevation at each query point.
The RDD2 altimeter compares water under the centre with the highest solid
support. Contact uses the bottom of each of the 13 rotated collision probes,
so a single skid crossing a bank can trigger impact. These queries use the
resting water surface and are independent of camera detail and animated
ripples. The coast has its own shoreline index for the F-16.

Golden Gate uses the same bed samples and mesh diagonals for the rendered
coast and aircraft contacts. The reference bay has 18,491 water triangles
in a 110,349-byte gzip payload. The player retains the shoreline as visual
tiles change. Both hosts use Modelica to classify the body and three
wheel positions, including the open water under the bridge.

## Tapawingo to Purdue University Airport

The optional `preview --region` export builds a fixed four-by-two rectangle
of survey squares with EPSG:3857 bounds `[-9681640, 4923410, -9672040, 4928210]`.
The original Tapawingo survey occupies the northeast square. The seven
adjacent squares keep the same origin, elevation datum and vehicle session.
The `park` and `airfield` starts belong to the same `TapawingoSurvey` world.

**Offline preparation** combines a pinned OpenStreetMap extract with Indiana
GIO imagery and bare-earth elevations. The region uses a 513 × 257 grid
with roughly 14.27 m between elevation samples. Its 112 ground patches each
store 33 × 33 shared elevation posts and 129 × 129 ground cover labels.
The denser cover samples refine material boundaries. They add no elevation
measurements. The installer includes the regional ground in Modelica's
contact data.

The exporter clips outlying footprints to the extension. OSM building and
amenity tags guide facade style. The Modelica roof network estimates height
and relief from plan geometry and optical features. Each outlying exterior
has one oriented collision box. Accessible interiors and detailed collision
surfaces remain limited to selected buildings in the original survey.

`HorizonLand.OpticalCanopy` estimates trees from local colour and contrast.
Stable cell coordinates determine candidate positions, size and variation.
Roads, roofs, the river and aeroway clearances remove conflicting stems.
The exporter extends Wabash water and bed elevations from the OSM channel
and the same Modelica river profile. OSM runway and taxiway features provide
the airport layout. Pavement and markings are procedural approximations.

Active railway ways define track alignments. `Railway.Section` uses gauge,
width and bridge tags to size the track bed, rails, sleepers and platform.
The exporter joins connected bridge segments before deriving a grade from
the abutments. `Railway.Station` uses existing station footprints to size
roofs and awnings. Mapped transport shelters beside a train platform add
waiting areas. Station signs use the public building name. The passenger
facilities approximate the layout and have no simulated train service.

**During flight**, both hosts build the requested ground or building level
from its recipe. Streets stream as finished sectors. Trees, river geometry,
railways and aeroways are prepared layers. Sampling elevation, processing raw OSM,
training and optical canopy inference happen before the flight. A client
needs the prepared data and shared generator. It cannot continue beyond
the prepared survey by fetching new map data on its own.

### Regional delivery measurements

The [reference preparation](README.md#prepare-openstreetmap-inputs) yielded
112 ground patches and 2,256 outlying buildings in 136 districts.
`district-parity.mjs --measure` compared all 496 generated GLBs against the
native references in both traversal orders. The bytes matched for this
build. The table counts all 248 recipes once and measures the two possible
mesh levels separately.

| Ground and building delivery | Bytes |
| --- | ---: |
| Compressed recipes only | 1,489,591 |
| Recipes and model weights | 1,493,342 |
| Recipes, weights, browser loader and gzip-compressed WASM | 1,730,480 |
| Individually gzipped distant meshes | 8,914,458 |
| Individually gzipped close meshes | 133,567,087 |
| Shared ground textures needed by either path | 2,241,768 |

A flight only requests a subset of these components. On a short
route with an empty cache, a few distant meshes may cost less than the
generator. The player, vehicle sessions, central survey, textures for other
materials, contact data, roads and static layers are additional costs.
The street check separately verified 9 core and 57 regional sectors in this
snapshot. Road geometry, material maps and manifests have their own budget.

See [the installation and parity checks](README.md) and
[the traffic replay checks](REPLAY.md). A native session can publish its
street clock and daylight to native and browser observers. Each observer
checks the survey and Modelica rules, reconstructs ambient cars and
pedestrians from local routes and chooses detail from its own camera.
The motion checks compare the same samples across hosts, including seeks.
Weather, player interactions and simulation version agreement remain
separate multiplayer work.

## What a player should see

* Use public elevation, shoreline, orthophoto, street, place, footprint and
  canopy data for the geography. Keep measured heights and named landmarks
  where available. Preserve the outline of mountains and skylines across LODs.
* Use a learned model for uncertain features, then enforce connected roads,
  accessible floors and clearance under bridges. Give identical evidence to
  both hosts. Reuse keyed assets for unique structures. Use local construction
  practices, scripts, traffic conventions, vegetation and climate to guide
  generation in different regions.
* At street level compare the actual camera views against the supplied AirSim
  references for lighting, material scale, silhouettes, shadows and detail.
  Check the same scene at noon, dusk and night in rain, snow and dry weather,
  with seasonal vegetation and ground cover. View the scene through windows
  before entering it and verify the same furniture, lighting and collision.
* Test transitions from a moving aircraft to a street to a walkable interior,
  including reverse travel and revisiting an evicted tile.

## Reproducibility and download budget

Pin the source snapshot, model weights, generator version, coordinate datum,
region policy, weather timeline and simulation epoch for each multiplayer
session. Use stable feature IDs, canonical spatial ownership and explicit
ordering. Keep scenery and gameplay decisions in Modelica. Use Rust for
geodata, packaging, mesh construction and portable execution, and let the
viewer request and draw the selected LOD.

Test two fresh clients with different camera routes, tile arrival orders and
render rates. Compare canonical geometry, collisions, actor identities and
poses at identical simulation ticks. Visual simplification must preserve
the same physical surface, actor trajectories and navigable spaces.
Track cold and warm bytes, generation latency, peak memory and frame time
against precomputed tiles before claiming a download or performance win.

## Reference routes

* Tapawingo Park to Purdue Airport for an urban and airport transition,
  downtown overpasses, parking garages, doors, traffic and named buildings.
* A simulated F-16 crossing at Golden Gate for water, coastal relief,
  suspension geometry, high-speed loading and deck clearance.
* Bear Lake in Rocky Mountain National Park for mountains, water, ecological
  zones and the interaction of season and altitude.
* Future coverage includes Grand Canyon relief, coast redwood stands and
  Liberty Island. Validate these against independent geographic references.
