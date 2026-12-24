# Indianapolis visual and driving roadmap

Build an original, georeferenced Indianapolis for Rumoca. The visual target is a
city that holds up from the driver's seat and at aerial scale, with the density
and lighting of a modern open-world game. The initial playable route connects
Monument Circle, Washington Street, Virginia Avenue, and Fountain Square, with
an interstate entrance, exit, and return into the street grid. The downtown
preview already provides IndyGIS geometry, surveyed terrain, two visual LODs,
and calibrated RGB-D recording.

The seven milestones below are substantial PRs. Estimates are for handwritten
production code, tests, and authoring scripts. Generated Modelica tables,
baked meshes, imagery, scenes, and side-by-side captures are separate
deliverables. A PR should land a complete feature across its authoring,
runtime, and verification paths. The estimates are planning ranges.

## PR 1 · Geospatial source pipeline and high-resolution terrain

Estimated at 2,000–4,000 lines. Depends on current Indianapolis pack.

- Define the source inventory for each district with collection date, license,
  bounds, coordinate reference system, vertical datum, verification status,
  and reproducible fetch and bake commands. Retain small fixtures in Git and
  store large source snapshots by digest with the pack's build inputs.
- Merge the road and building geometry we already have from IndyGIS with
  LiDAR-derived terrain and building heights. Use NAD83 grid coordinates and
  a documented height datum throughout the authoring pipeline. Preserve the
  model's local origin for existing SLAM recordings and scenarios.
- Use Indiana's CC0 orthophotos on exposed terrain, including parks,
  medians, parking lots, embankments, and the canal corridor. Mask visible
  aircraft-era cars, long baked shadows, and road markings where simulator
  assets supply that detail. Create tile-edge gutters and a shared mip policy.
- Use the FHWA inventory and local surveys for bridges. If we use OSM topology or
  street furniture, keep a pinned extract and original feature IDs. Attribute
  OpenStreetMap in the simulator and provide any derivative database required
  by ODbL. Keep artist-authored assets independently sourced.
- Bake a high-resolution pilot tile near Bates Street with terrain collision,
  imagery, and the existing street profile. Extend the bake to the whole
  original district after the pilot is repeatable.

Build the pilot twice from pinned inputs and match the output
inventory. Compare at least ten known locations on the LiDAR, terrain mesh,
and physics surface. Check northing, the vertical unit conversion, adjacent
tile edges, and the loss of detail at each terrain LOD.

[IndyGIS](https://data.indy.gov/) · [Indiana elevation data](https://gis.iu.edu/s/isdp/page/20162020elevation) · [CC0 aerial imagery](https://registry.opendata.aws/in-imagery/) · [FHWA bridge data](https://www.fhwa.dot.gov/bridge/nbi/nbi_data.cfm) · [OSM licensing](https://osmfoundation.org/wiki/Licence_and_Legal_FAQ)

## PR 2 · Multilevel roads, highway access, bridges, and underpasses

Estimated at 3,000–6,000 lines. Depends on PR 1 source and coordinate contract.

- Author a directed road graph with grade-separated junctions, lane groups,
  approach and ramp curves, deck elevations, shoulders, superelevation, and
  clearance data. Mark measured and estimated values in the source records.
- Generate render meshes, stable collision surfaces, and lane connections
  from the same geometry. Use an explicit surface query at each wheel that
  selects the reachable road relative to the wheel's position and prior
  contact. Add solid decks, piers, walls, and underside clearance checks.
- Build Bates Street above the I-65 corridor as the first two-level witness.
  Extend the road graph to a complete signed entrance/exit loop, including
  acceleration and deceleration lanes. Model curb returns, crosswalks, and
  drainage wherever ramps join the city street grid.
- Keep traffic rules and physical surfaces in the model or compiled scenario.
  Publish mesh references and road data to both Three.js and Bevy. Give SLAM
  and other algorithms the same road frame and repeatable route start points.
- Publish a simple traffic test for lane routing and wrong-way edges. Vehicle
  behavior expands in PR 6.

Drive the upper and lower Bates routes in both directions.
Complete the entrance/exit loop without teleporting. Check for tire-contact
changes at deck and tile seams, route connectivity by level, cab clearance,
and collision with a pier or low deck. Record both routes with RGB-D and verify
that both hosts agree on poses and contacts.

## PR 3 · Building reconstruction and a finished street-level district

Estimated at 3,000–7,000 lines. Depends on PR 1, PR 2 surface seams.

- Use footprints and airborne LiDAR to recover building heights, setbacks,
  and roof shapes. Audit the consistency of acquisition dates and trace
  landmark footprints against the survey.
- Author Monument Circle, the major facades along Washington and Virginia,
  and Fountain Square landmarks in Blender. Use FreeCAD for parametric
  structures where repeatable dimensions matter. Keep editable sources
  beside the content and export GLBs with connected pivots, material slots,
  and simplified collision.
- Build reusable sets for limestone, brick, curtain walls, storefronts,
  row houses, detached houses, warehouses, and fuel stations. Put shared
  sets in the pack resources. Use original materials or materials licensed
  for redistribution.
- Dress the driving route with actual street furniture, curbs, signs,
  retaining walls, vegetation, utility poles, entrances, and distinct
  storefronts. Use surveyed placement, owned photographs, and artist
  overrides where source data leaves gaps.
- Bake separate street-level details, building shells, and distant skyline
  meshes. Preserve repeatable visual features where the sensor can observe
  them.

Capture consistent reference angles for downtown, the
corridor, Fountain Square, and the highway. Review building silhouettes
from overhead and material scale and texture continuity at windshield height.
Verify that the underlying contact mesh and LOD tiers align at intersections.

## PR 4 · Lighting, surface materials, weather, and sensor views

Estimated at 4,000–8,000 lines. Depends on PR 3 showpiece district and
PR 2 road meshes.

- Establish a renderer-neutral material and lighting contract for glTF
  PBR assets, physically meaningful exposure, color space, light intensity,
  emissive surfaces, shadow settings, and reflection probes.
- Implement and verify the contract in Three.js and Bevy. Add sun and sky,
  stable contact and distance shadows, streetlights, headlamps, window and
  shop lighting, wetness, and controlled reflections. Prioritize dusk and
  night before adding rain and fog.
- Author asphalt, sidewalks, and storefront materials at real scales.
  Capture intentional differences between clear midday, sunset, dry night,
  and wet night. Use matched references for each setup.
- Keep display effects distinct from sensor projection and ground truth.
  Declare which weather and post-processing modes affect each sensor.
  Export color and depth with matched timestamps and a reproducible seed.

Use locked cameras and scene settings for cross-renderer
comparisons. Confirm readable lane paint at dusk, plausible headlights on
wet roads, stable shadows while moving, and consistent sensor depth.
Measure frame time before and after each lighting tier.

## PR 5 · World streaming, LOD, and performance scale-up

Estimated at 3,000–6,000 lines. Depends on PRs 2–4 for representative assets.

- Add a hierarchical tile tree with screen-space detail selection, an
  authored skyline tier, stable tile seams, and translation through the
  selected local coordinate origin as the world grows. Keep collision
  eligibility independent of the render camera and LOD.
- Preload from vehicle speed, route choices, and camera direction. Add
  priority and cancellation, CPU/GPU residency budgets, and unload
  thresholds that avoid repeated swapping.
- Batch repeated props and vegetation, compress meshes and textures where both
  hosts support their formats, and ship size tiers for lower-memory devices.
  Make the local pack usable offline and let the online catalog fetch by
  region and immutable asset revision.
- Instrument decode and upload times, draw calls, peak residency, stall
  duration, and effective simulation rate. Run a cold-cache, warm-cache,
  and offline replay across the district, at highway speed, with recording
  on and off.

On a documented desktop reference configuration, aim for
1080p at 60 FPS with p95 frame time under 22 ms. Establish a 30 FPS low-tier
budget on a reference integrated-GPU device. Publish actual measurements,
then tune budgets from them. Drive the full loop without missing road tiles
or losing contact. Prove that changing camera or LOD leaves vehicle
ground-truth replay unchanged.

## PR 6 · Street activity and simulation workloads

Estimated at 3,000–7,000 lines. Depends on PR 2 graph, PR 4 lighting,
PR 5 streaming budget.

- Add modeled intersection phases, route-following traffic, merge and yield
  behavior, parked vehicles, transit stops, and pedestrians where the road
  graph and authored crossings support them.
- Add repeatable traffic and pedestrian scenarios for SLAM, planning, and
  perception work. Preserve deterministic seeds, timestamps, labels,
  and route starts across compatible builds.
- Add district sound layers and near/far representation for moving agents.
  Move heavy asset activation into the streaming budget and retain concise
  telemetry for benchmarking.
- Provide traffic-free, typical-traffic, and stress-test scenarios using
  the same geometry and lane graph.

Repeat an identical seeded route and compare ground truth
and agent trajectories. Verify traffic can enter, merge, exit, and cross
the two-level route without changing surfaces incorrectly. Measure the frame
and simulation rate impact from each scenario.

## PR 7 · Release an expandable Indianapolis pack

Estimated at 2,000–4,000 lines. Depends on PRs 1–6.

- Expand coverage along the selected corridors once the pilot meets visual,
  performance, and route gates. Use district boundaries that permit
  independent authoring, baking, installation, and updates.
- Publish a signed pack manifest, source inventory, reproducible offline
  bundle, browser and native launch entries, and a reference route file.
  Include cold-start and asset-compatibility tests.
- Ship a review gallery with fixed camera comparisons and a recorded driving
  loop. Report unsupported renderer features, regions with estimated data,
  and any differences between browser and native capture.
- Keep contribution documentation for bringing in another district, adding a
  building or road profile, and verifying it against the common pipeline.

Install the released pack from scratch, drive both floors of
the first crossing, complete the highway loop, and replay the recorded route
offline in the supported hosts. Rebuild one district with an independent
author's checkout and verify the published asset and source provenance.

## Beltway coverage

Scale the downtown world toward the complete 53-mile I-465 beltway. Use
INDOT's interchange inventory to track mainline directions, ramps, loop
connections, overpasses, and underpasses. Keep full-resolution assets for
selected streets and landmarks. Render the rest from reusable buildings and
materials placed on GIS footprints. Reuse the same lane, contact, and
collision data across visual LODs. Deliver caches by region so the simulator
can start with downtown installed and download the beltway in sections.

The acceptance run drives both directions around I-465 and uses representative
entrances and exits from each sector. Capture tile availability, p95 frame
time, peak memory, and simulation time against distance traveled. Repeat the
same routes from a cold and warm cache. Keep the map-wide routing graph and
locally required contact data available while visual tiles load or unload.
[INDOT mile markers](https://www.in.gov/indot/resources/maps/interstate-routes-mile-markers-and-exit-numbering/)
· [INDOT I-465 interchange drawings](https://www.in.gov/indot/resources/maps/interchange-book/i-465-indianapolis/)

## CARLA asset reuse and benchmark maps

Use finished CARLA streets as a street-level benchmark for silhouette and
material detail, sensible placement of roadside props, sight lines at
intersections, vegetation, and wet weather. Keep the visual comparison
separate from the benchmark for calibrated sensors, repeatable traffic, and
simulation performance. Use fixed simulation ticks and match RGB, depth,
camera pose and, when available, lidar and semantic labels by frame ID.
Evaluate the same route and seed with traffic, weather, and appearance
variation controlled independently.
[CARLA synchrony and fixed time steps](https://carla.readthedocs.io/en/latest/adv_synchrony_timestep/)

Start individual asset imports with small generic static props such as
benches, bins, and bus shelters. Use CARLA's public content repository at
a pinned revision. Keep source paths, upstream credit, CC BY 4.0 notice,
and conversion changes alongside the portable GLB. Use the matching Unreal
Editor for packages that need the material graph baked. Establish a visual
triangle budget and simplified collision before adding a prop to more than
one tile. Verify asset-level provenance for third-party content.
[CARLA content license](https://bitbucket.org/carla-simulator/carla-content/src/master/LICENSE)
· [CARLA props catalogue](https://carla.readthedocs.io/en/latest/catalogue_props/)
· [Unreal glTF export](https://dev.epicgames.com/documentation/en-us/unreal-engine/how-the-gltf-exporter-handles-unreal-engine-content)

A whole CARLA town can be a separate Rumoca pack. The public Town01 OpenDRIVE
file at content revision `2ff5d92bd388ed4171df637cb44c2c9f5ee9b4ed` contains
122 road records and 12 junctions. Import the
OpenDRIVE file for lanes, junctions, grades, and landmarks. Export the
corresponding level geometry and material textures to GLB tiles in the same
coordinate frame. Convert collision and actor placement independently. Verify
one intersection and a closed drive against the same map in CARLA before
expanding to larger towns. The acceptance run checks lane routing, grade
continuity, camera projection, semantic IDs, and the alignment of geometry
with the OpenDRIVE road definition. CARLA's digital twin pipeline already
writes per-tile GLBs and a manifest before opening Unreal, which makes that
output suitable for exercising the same importer.
[CARLA digital twin pipeline](https://github.com/carla-simulator/carla/blob/ue58-dev/Docs/content_authoring_maps_digital_twin.md)
· [CARLA map and OpenDRIVE API](https://carla.readthedocs.io/en/latest/core_map/)
· [CARLA large-map input format](https://carla.readthedocs.io/en/latest/large_map_import/)
