# Coastal Drive

An original drive from the existing downtown district onto an uphill highway,
through the Pine Ridge exit, and down to South Beach. The Modelica terrain
runs continuously while the browser loads the visible GLB tiles. The prototype
uses the Rumoca Defender plant with a simple procedural vehicle shell.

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
rumoca compile content/worlds/coastal-drive/modelica/CoastalDrive/Drive.mo \
  --source-root content/worlds/coastal-drive/modelica \
  --source-root modelica/Rumoca -m CoastalDrive.Drive --target fmi-ls-wasm -o /tmp/coastal-fmu
node packages/sim/build-runtime.mjs /tmp/coastal-fmu/CoastalDrive_Drive.fmu \
  /tmp/coastal-runtime --built-from "$(git rev-parse HEAD)" --library modelica/Rumoca
node packages/sim/stage-coastal-preview.mjs /tmp/coastal-runtime /tmp/coastal-site
```

Serve `/tmp/coastal-site` with an HTTP server and open `index.html`.
To offer the same world-and-entity picker as Ocean, pass the staged folder to
Rumoca Sim's build or development server as `--pack coastal-drive=/tmp/coastal-site`.
The site publishes it as `coastal-drive/` beside the entry page and lists it in
`packs.json`. The launcher offers the pack when that list names it and its
manifest declares the world and entity.
`routes.json` contains the authored roads, exits, and signs. `pack.json`
declares the launched world and entity. Stage output includes the map, two
generated versions of each tile, the existing City scene, and the FMI runtime.

The downtown GLB reuses the [City pack assets and credits](../Worlds/City/Resources/README.md).
The terrain, procedural houses and palms, signs, and car shell are original
to this pack. For the next scale test, add a region outside the current
corridor and measure load latency at highway speed before expanding the grid.
