# Simulation pack roadmap

The simulator should open a useful Empty World with a camera and a grid
before any content is installed. A user can browse installed and downloadable
worlds and entities from the same launcher. Selecting content installs the
compatible scenario runtime and its needed assets. Installed products can
run offline. Users who only need functions such as `Rumoca.FFT` can install
the small Modelica library on its own.

This roadmap builds on the [system composition proposal](system-composition-review.md)
and the [RumPakStd source package](../../../../modelica/packs/RumPakStd/README.md).
Each milestone includes a condition a maintainer can verify.

## 1. Establish model and release boundaries

| Deliverable | Acceptance check |
| --- | --- |
| Keep shared interfaces, systems, and math under `modelica/Rumoca`. Give the Standard Pack its own top-level Modelica package under `modelica/packs/RumPakStd`. | Load each named package at its declared path. Compile core FFT with the pack absent and compile a Standard Pack world against the same core. |
| Release the core library and an optional, self-contained Standard Pack bundle from one tagged commit. Stamp the same release version on the core in both downloads and declare it in the pack's Modelica dependency. | Inspect both ZIPs. Compare their core package declarations. Verify that the core ZIP contains the FFT and that only the Standard Pack ZIP contains the authored worlds and assets. |
| Generate pack and runtime provenance during CI. Declare a supported runtime compatibility ID and retain the build commit for diagnostics. | The assembler refuses a pack with an incompatible declared core version or a duplicate Modelica root. A runtime with mismatched provenance fails before starting the scenario. |

## 2. Boot and inspect an Empty World

The browser opens Empty World at `/sim/`. Build the standalone page with
`node packages/sim/build.mjs SITE_FOLDER --core-only` and serve the folder
over local HTTP. The grid and camera use the files bundled in that build.
With the full simulator, **Choose world** opens the launcher. Empty World
offers **None**, plus **Defender 110** when its runtime is available.

The Model Explorer collapses alongside the viewport and opens from the bottom
on phones. In the browser's Empty World and City driving scenes, the entity
list comes from the runtime's Render System. Selecting a vehicle focuses the
camera. The Defender declares its drive power limit in its model metadata.
The browser edits it only when the compiled runtime exposes a matching FMI
tunable parameter. Other exported parameters appear as read-only values.

`packages/sim/check-empty-world.mjs SIM_URL` exercises camera focus, grid
spacing, mobile collapse, and the Defender's response to live changes. Pass
`--core-only` for the standalone build. The browser explorer can also add
compatible models from the bundled pack and additional launcher `pack` URLs.
Each addition opens a live instance in the current scene. The portable
composition description and the corresponding
Bevy inspector remain part of this milestone.

- Add a pack-independent scene to the simulator shell with flat terrain, a
  visible grid, and camera controls. Keep this entry point available from
  startup and when a catalog fails. Compiled scenario products can include
  the same reusable Modelica world interfaces.
- Add optional binding of an entity after the base scene opens. The existing
  Defender demo is the first example with an entity. Preserve the “None”
  choice for Empty World and explain why an unavailable entity needs a pack.
- Publish the current composition and runtime requirements to an inspector.
  Use the same scene metadata in the existing Bevy host and the browser.

**Done when** a clean simulator install boots with no packs, network access
disabled, and no installed Modelica toolchain. An automated test can orbit
and pan the Empty World and revisit it after an unavailable pack error.

## 3. Install and discover local packs

- Pick one platform-appropriate default pack directory and expose its
  location in the launcher. Support an explicit directory override.
- Define the published-product manifest separately from the source package
  manifest. The product manifest carries a pack ID, immutable revision,
  available worlds and entities, compatible runtime IDs and platforms, and
  the resource addresses for each product. It also identifies its origin
  when installed from a catalog.
- Read manifests at startup and when the pack directory changes. Register
  entries that pass the shared compatibility check. Show incompatible
  installed entries with the required simulator build or runtime ID. Leave
  the user’s existing files in place.
- Accept extracted local bundles with manifest-relative asset paths. Open a
  supported product directly from disk in the native host. Browser deployments
  can use the server or browser-managed storage for their local cache.

**Done when** a user can copy a pack into the directory, launch it offline,
and see a targeted error for a mismatched runtime. Automated cases cover a
missing dependency, duplicate entries, relocatable bundles, and an existing
installation after an interrupted replacement.

## 4. Discover and install from online catalogs

The web deployment ships `RumPakStd` on GitHub Pages and adds `RumPakCities`
on Cloudflare. The Model Browser and browser simulator use the hosted
catalog to discover Indianapolis. The simulator streams its prebuilt
scenery tiles as the vehicle moves. This is a first step toward the shared
online catalog used by native and web hosts.


- Fetch a compact index from configurable catalog URLs while showing local
  entries. The launcher's initial request should transfer metadata only.
  Display catalog provenance, available revisions, compatibility, and
  estimated download size.
- Use the same manifest parser and compatibility logic as local discovery.
  Before opening a runtime, validate its actual target and build identity
  against the selected offer. Discovery metadata is published by the same
  pipeline as the downloadable artifacts.
- Selecting a world and entity resolves a compatible scenario product.
  Download only its runtime, dependencies, requested region, and needed
  assets. Reuse identical assets from the local cache. Install into a
  temporary location and publish the manifest only after validation. Support
  removal and repair through the same library view.
- Ship Coastal Drive as the first streaming witness. Request near scenery
  before the vehicle reaches it. Keep independently cached distant LODs.
  Offer an explicit offline download for the full route.

**Done when** a fresh user can discover Coastal Drive without a bulk download,
install the selected product, follow its route, and launch again offline.
Measure the startup metadata bytes, time to first playable scene, time to
first visible tile, peak cache size, and bytes saved on a second install.

## 5. Preserve installs across upgrades

- Start with exact compatibility for compiled simulation runtime products.
  Generate the ID from the build's core and runtime contract. Keep user-facing
  release numbers for support and Modelica dependency declarations. A versioned
  manifest schema governs the catalog format separately.
- Keep compatible revisions side by side. Older simulators can continue to
  load their installed revisions. Catalogs can offer another compatible
  product for a newer simulator. The launcher explains when a matching
  product is unavailable. Give users a choice before removing older installs.
- Reuse meshes, textures, and audio across revisions when their formats and
  content match. Keep saved scenario references by pack, revision, and stable
  model ID. Report a migrated or missing identifier explicitly when loading
  an older save.
- Expand the accepted runtime IDs only when the new host passes a named
  cross-release fixture. Start with one prior release, record the supported
  range, and add migration coverage for any changed manifest field or binding.

**Done when** two neighboring releases can coexist, an older installation
still boots offline, and a newer installation can acquire its matching
runtime without losing user data. Verify a compatible reuse case and a
genuinely incompatible case.

## 6. Validate the host contract and add adapters

- Use Bevy as the reference host. Play back the same Defender trace in a
  headless client and in Bevy. Compare committed observations at identical
  simulation times with different rendering cadence, and exercise reset,
  pause, coordinate conversion, and missing asset handling.
- Prototype scoped composition metadata with Empty World and a content-owned
  Ocean interaction. Verify controller producer conflicts, missing world
  fields, and incompatible port shapes at composition or load time.
- Use observed integration needs to define a small shared native adapter
  boundary for Unity, Unreal, and Gazebo. Reuse the same runtime artifacts,
  timing contract, pack compatibility checks, and physics-ownership model.
  Start each integration with a portable sample and headless conformance
  check before adding engine-specific editing features.

**Done when** each implemented host can load the same compatible product and
reproduce the reference trajectory under the declared step policy. Renderer
and runtime safeguards can then be tested independently.
