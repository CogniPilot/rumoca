# Coastal Drive

An original drive from the existing downtown district onto an uphill highway,
through the Pine Ridge exit, and down to South Beach. The Modelica terrain
runs continuously while the browser loads the visible GLB tiles. The Defender's
chassis and individual wheels use the Render System poses.
The shared [Defender asset](../../../Entities/GroundVehicle/Defender110/Resources/README.md)
includes the cabin and glazing.

The grid uses 192 m tiles. Near tiles have finer terrain and facade details.
Far tiles keep a coarse landscape and skyline. The viewer prefetches ahead of
the vehicle, caps concurrent requests, and keeps the current tile until its
replacement is ready. Road geometry and the route map are shared across the
tile boundaries. Terrain stays in a single world coordinate frame.

South Beach uses the ocean world's curling wave profile and run-up timing.
Nearby surf adds an overturning lip, foam and spray. The middle distance uses
cheaper wave meshes without spray, and the far ocean uses a coarse water grid
with animated whitewater. Use **View the surf** to see the beach from shore.

## Build

Use Rumoca's FMI-LS-Wasm toolchain and Node 22. Supply your MSL source roots
with `--source-root` when they are outside the compiler's search path.

```sh
node modelica/packs/assemble-library.mjs /tmp/coastal-library --builtin
rumoca compile /tmp/coastal-library/RumPakStd/Worlds/Outdoor/CoastalDrive/Drive.mo \
  --source-root /tmp/coastal-library -m RumPakStd.Worlds.Outdoor.CoastalDrive.Drive --target fmi-ls-wasm -o /tmp/coastal-fmu
rumoca compile /tmp/coastal-library/RumPakStd/Worlds/Outdoor/CoastalDrive/Surface.mo \
  --source-root /tmp/coastal-library -m RumPakStd.Worlds.Outdoor.CoastalDrive.Surface --target fmi-ls-wasm -o /tmp/coastal-fmu
node packages/sim/build-runtime.mjs /tmp/coastal-fmu/RumPakStd_Worlds_Outdoor_CoastalDrive_Drive.fmu \
  /tmp/coastal-runtime --built-from "$(git rev-parse HEAD)" --library /tmp/coastal-library
node packages/sim/build-runtime.mjs /tmp/coastal-fmu/RumPakStd_Worlds_Outdoor_CoastalDrive_Surface.fmu \
  /tmp/coastal-surface --built-from "$(git rev-parse HEAD)" --library /tmp/coastal-library
node packages/sim/stage-coastal-preview.mjs /tmp/coastal-runtime /tmp/coastal-site /tmp/coastal-surface
```

Serve `/tmp/coastal-site` with an HTTP server and open `index.html`.
To offer the same world-and-entity picker as Ocean, pass the staged folder to
Rumoca Sim's build or development server as `--pack coastal-drive=/tmp/coastal-site`.
The site publishes it as `coastal-drive/` beside the entry page and lists it in
`packs.json`. The launcher offers the pack when that list names it and its
manifest declares the world and entity.
`routes.json` contains the authored roads, exits, and signs. `pack.json`
declares the launched world and entity. Stage output includes the map, two
generated versions of each tile, the existing City scene, and the drive
runtime. Staging samples the Modelica surface runtime for the terrain mesh,
shoreline, and sign elevations.

The downtown GLB reuses the [City assets and credits](../City/Resources/README.md).
The world manifest turns on its streetlights at dusk. Its central traffic
signals follow the world’s `RumPakStd.Systems.TrafficLights` instance.
The terrain, procedural houses and palms, signs, and roadside props are original
to this world. For the next scale test, add a region outside the current
corridor and measure load latency at highway speed before expanding the grid.

## Add a model

**Model Explorer → +** lists pack entities with a compatible drive product
for this world. A drive entry can opt in by declaring `spawn.origin`
(east, north and heading in metres and radians) and `spawn.spacing` (east
and north increments for additional instances). The entity's `metadata`
address supplies the origin parameters, optional driver inputs and GLB.
Drive products expose one entity through the Render System. Relative
addresses resolve against the manifest that declares them.

The selected vehicle receives the driving controls. Each spawned vehicle
interacts with the authored terrain and static obstacles through its runtime.
Cross-vehicle collision and multiplayer replication of spawned instances
remain outside this browser implementation.
