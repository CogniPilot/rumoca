# Bevy Native Host

Use `cargo lab-bevy` to open Rumoca Lab with Bevy. If you already have a Bevy application, depend directly on `rumoca-adapter-bevy`. The [LunCo integration plan](lunco-integration.md) illustrates the worker and scheduling boundary. The FMU importer, launcher, scene assets and window live in `rumoca-lab-bevy`.

Start in borderless fullscreen with `cargo lab-bevy --fullscreen`. Press **F11**
in the launcher or during a session to switch between fullscreen and windowed mode.
In a session, choose **Settings → Interface** to change the theme and text size.

Modelica defines the equations, entity identities, and model presentation data.
Bevy schedules the native host's systems and renders the state it receives.
The browser viewer uses the same model-owned camera, audio, and action metadata
with Three.js and Web Audio. World-specific code supplies the scene and spawn
locations.

The sample imports a native FMI 3 Co-Simulation FMU and binds the
`Rumoca.Simulation.Systems.Render` entity table once. The table has
`id[n]`, `meshId[n]`, and `pose[n,7]` Float64 arrays. Pose rows contain metres in
east, north, up order, followed by a scalar-first quaternion. The host reads
the three value references in a single call into a retained numeric buffer.
Bevy keeps a stable entity for each ID and maps the poses to its Y-up basis.
The sample tests also open AgiBot's model-owned `presentation.json` and mount
its two camera views, audio descriptors, and control actions as ECS components.

Interactive hosts can step physics on its communication clock and publish poses
at display cadence. Headless training can skip pose publication. A bundled app
can embed a [prepared simulation component](simulation-runtime.md#native-compilation-reuse)
and publish the same entity table from the native runtime. The FMU interface
allows the host to load compatible compiled models at runtime.

## Run the sample on Linux x86-64

Use a current `rumoca` CLI with FMI packaging enabled and an MSL checkout.
Set `MSL` to the checkout root. Run from the repository root in the Nix
development environment with a C compiler, `zip`, and libclang for `fmi-sys`.

```sh
demo=examples/bevy-world/target/fmu-demo
rumoca compile examples/bevy-world/BevyWorld.mo --model BevyWorld \
  --source-root modelica/Rumoca/Simulation/Core/package.mo \
  --source-root modelica/Rumoca/Simulation/Systems/Render.mo \
  --source-root "$MSL/Modelica/Icons.mo" --target fmi3 -o "$demo"
headers="$PWD/crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers"
(
  cd "$demo/BevyWorld"
  model_id=$(sed -n 's/.*<CoSimulation modelIdentifier="\([^"]*\)".*/\1/p' modelDescription.xml)
  binary="binaries/x86_64-linux/$model_id.so"
  mkdir -p binaries/x86_64-linux
  cc -shared -fPIC -O2 -std=c11 -DFMI3_OVERRIDE_FUNCTION_PREFIX=1 \
    -I sources -I "$headers" sources/*.c -lm -o "$binary"
  cp ../BevyWorld.fmu ../BevyWorld-native.fmu
  zip -q ../BevyWorld-native.fmu "$binary"
)
export BINDGEN_EXTRA_CLANG_ARGS="$(cat "$NIX_CC/nix-support/libc-cflags")"
cargo run --locked --manifest-path crates/rumoca-lab-bevy/Cargo.toml \
  --features native-fmi --bin rumoca-lab-bevy-world -- \
  "$demo/BevyWorld-native.fmu" drive 1.25
```

After 0.2 simulated seconds the moving marker should be at `(0.25, 2, -1)` in
Bevy coordinates. The fixed marker should remain at `(3, 2, -1)`. The sample
runs headlessly and prints timings for load, physics, batched pose readback,
and ECS updates. The sample accepts a compiled FMI 3 library for the host
platform. Native FMUs execute code in the host process, so use FMUs from a
trusted source.

Run the headless adapter and optional presentation tests independently of the FMU build.

```sh
cargo test --locked --manifest-path crates/rumoca-adapter-bevy/Cargo.toml
cargo test --locked --all-features --manifest-path crates/rumoca-adapter-bevy/Cargo.toml
cargo test --locked --features camera --manifest-path crates/rumoca-lab-bevy/Cargo.toml
```

The optional `gpu-validation` suite needs a graphics adapter. It exercises
the cockpit textures, ground lights and compute kernels. To see measurement
rows, append `-- --nocapture` to the first command. The independent
`glb-benchmark` compares the scene reader with the glTF reference reader.
It uses Blender for the Standard Pack meshes before timing begins.

```sh
cargo test --locked --manifest-path crates/rumoca-lab-bevy/Cargo.toml --features gpu-validation --bin rumoca-lab-bevy
cargo test --locked --release --manifest-path crates/rumoca-lab/Cargo.toml --no-default-features --features glb-benchmark --lib read_glb -- --nocapture
```

For web builds, put the directory containing this checkout’s
`rumoca-lab-codegen` on `PATH` to reuse it. Without it the build invokes
Cargo. Both `packages/lab/build.mjs` and `packages/lab/serve.mjs` accept
`--scene DIRECTORY` to reuse the matching `rumoca_scene.js` and
`rumoca_scene_bg.wasm` instead of running wasm-pack again.

## Open the desktop window

The native audio feature builds libopus from source. Install CMake and a C
compiler alongside the platform audio headers. The browser uses its built-in
audio decoder.

The `desktop` feature runs the same FMU in a Bevy window. It displays the
pose table as 3D markers. Hold W or S to set the sample's `drive` input, drag
to orbit, scroll to zoom, and press P to pause.

```sh
cargo run --locked --manifest-path crates/rumoca-lab-bevy/Cargo.toml \
  --features desktop --bin rumoca-lab-bevy -- \
  "$demo/BevyWorld-native.fmu" drive 1.25
```

## Walk AgiBot in City

The desktop viewer also opens the City GLB used by Rumoca Lab, including its
textures, and places the full AgiBot rig in the central junction. Set `preview`
and `runner` to the AgiBot preview bundle and walking executable accepted by
`packages/lab/serve-ocean-preview.mjs`. Bevy starts its own instance of the
same native SONIC runner and binds the output poses to the rig's mesh table.
The model's presentation file supplies the camera anchors and keys to both viewers.

```sh
presentation=modelica/packs/RumPakStd/Entities/AgibotA3Ultra/Resources/presentation.json
cargo run --locked --manifest-path crates/rumoca-lab-bevy/Cargo.toml \
  --features desktop --bin rumoca-lab-bevy -- \
  --city modelica/packs/RumPakStd/Worlds/City/Resources/Visualization \
  "$preview" "$presentation" "$runner"
```

W/S select forward or backward walking, A/D turn, V cycles orbit and FPV,
R respawns, and P pauses. Drag to orbit and scroll to zoom.

The window title shows display updates per second and simulated seconds per
wall-clock second. Pass `--timings` after the runner to log average terrain
sampling, runner round-trip, and pose application times. The simulation worker publishes
20 ms frames on its own clock. The renderer reads the latest frame for display.
Use the existing CUDA preview configuration with
`RUMOCA_AGIBOT_SUBSTEPS=4` for 5 ms physics steps.

## Browser HUD

The Bevy HUD also builds as a WebAssembly module. Use the preview server's
`--bevy-hud` option to serve the module in both Ocean and City.

```sh
wasm-pack build crates/rumoca-lab-bevy --release --target web \
  --out-dir target/bevy-web --out-name bevy_hud \
  --no-default-features --features web
```

The output directory is relative to the example crate unless an absolute
path is used. Select **Bevy** in the **HUD** picker. The browser retains the
world session and consumes the action messages from Bevy's UI systems.

## Browser scene renderer

Build the scene module into the same directory passed to the preview server's
`--bevy-hud` option. Keep the separate `bevy_hud` output to continue offering
the Bevy HUD independently.

```sh
wasm-pack build crates/rumoca-lab-bevy --release --target web \
  --out-dir "$(pwd)/target/bevy-web" --out-name bevy_scene \
  --no-default-features --features web-scene
```

Select **Bevy** in **Renderer**, or use `?renderer=bevy`.
The browser keeps the running world, camera and controls. The scene adapter
reads geometry and materials from the shared Three.js scene and batches
static instances for Bevy's WebGPU renderer. Bevy uses the viewport's pixel
budget and the scene's shadow settings. Its water shader draws animated
ripples and sky highlights. The Modelica and Three.js water passes also
provide effects such as scene reflections and refraction.

## Ocean with Bevy ECS

The Ocean Bevy ECS viewer uses the same `Rumoca.Simulation.Systems.Render`
pose format as the desktop host. The Whaler and regatta models publish the
entity IDs, mesh IDs and ENU poses for the boat, committee launch and deployed
marks through the Ocean FMU. The Bevy ECS viewer owns the scenery and GPU
resources and loads the GLBs with Bevy's glTF loader. The manifest in
`modelica/packs/RumPakStd/Worlds/Ocean/Resources/Visualization` maps the model's mesh IDs
to the GLB filenames. AgiBot receives body poses from the SONIC walking runner.

Set `OCEAN_URL` to a running Ocean preview with the scenery assets and the
AgiBot preview bundle. Set `CHROMIUM` to the browser executable. Bake the
scenery into the preview server's Bevy asset directory and build the module
alongside it.

```sh
npm ci --prefix packages/lab
ocean_assets="$PWD/target/bevy-web/ocean"
node packages/lab/bake-bevy-ocean.mjs "$OCEAN_URL" "$ocean_assets" "$CHROMIUM"
wasm-pack build crates/rumoca-lab-bevy --release --target web \
  --out-dir "$ocean_assets" --out-name bevy_ocean \
  --no-default-features --features web-ocean
```

Serve the parent directory with `--bevy-hud`. Open `/sim/bevy-ocean.html`
with `control=whaler` or `control=agibot`. Select **Bevy** in the **HUD**
picker to draw the HUD within the scene's Bevy app.

The page asks Bevy for each frame, and asks for none while the GPU has two
unfinished ones. To check this against the running preview:

```sh
node packages/lab/check-frame-queue.mjs "$OCEAN_URL" bevy-ocean
```

A browser without a GPU needs these arguments in `PLAYWRIGHT_CHROMIUM_ARGS`:
`--use-gl=angle --use-angle=swiftshader --enable-unsafe-swiftshader
--enable-unsafe-webgpu --use-webgpu-adapter=swiftshader
--enable-features=Vulkan --use-vulkan=swiftshader`.
