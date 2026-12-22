# Bevy Native Host

Modelica defines the equations, entity identities, and model presentation data.
Bevy schedules the native host's systems and renders the state it receives.
The browser viewer uses the same model-owned camera, audio, and action metadata
with Three.js and Web Audio. World-specific code supplies the scene and spawn
locations.

The sample imports a native FMI 3 Co-Simulation FMU and binds the
`Rumoca.Simulation.Core.Systems.Render` entity table once. The table has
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
cargo run --locked --manifest-path examples/bevy-world/Cargo.toml \
  --bin rumoca-bevy-world -- \
  "$demo/BevyWorld-native.fmu" drive 1.25
```

After 0.2 simulated seconds the moving marker should be at `(0.25, 2, -1)` in
Bevy coordinates. The fixed marker should remain at `(3, 2, -1)`. The sample
runs headlessly and prints timings for load, physics, batched pose readback,
and ECS updates. The sample accepts a compiled FMI 3 library for the host
platform. Native FMUs execute code in the host process, so use FMUs from a
trusted source.

Run the Bevy interface tests independently of the FMU build with
`cargo test --locked --manifest-path examples/bevy-world/Cargo.toml`.

## Open the desktop window

The `desktop` feature runs the same FMU in a Bevy window. It displays the
pose table as 3D markers. Hold W or S to set the sample's `drive` input, drag
to orbit, scroll to zoom, and press Space to pause.

```sh
cargo run --locked --manifest-path examples/bevy-world/Cargo.toml \
  --features desktop --bin rumoca-bevy-desktop -- \
  "$demo/BevyWorld-native.fmu" drive 1.25
```

## Walk AgiBot in City

The desktop viewer also opens the City GLB used by Rumoca Sim, including its
textures, and places the full AgiBot rig in the central junction. Set `preview`
and `runner` to the AgiBot preview bundle and walking executable accepted by
`packages/sim/serve-ocean-preview.mjs`. Bevy starts its own instance of the
same native SONIC runner and binds the output poses to the rig's mesh table.
The model's presentation file supplies the camera anchors and keys to both viewers.

```sh
presentation=modelica/Rumoca/Systems/Humanoid/AgibotA3Ultra/Resources/presentation.json
cargo run --locked --manifest-path examples/bevy-world/Cargo.toml \
  --features desktop --bin rumoca-bevy-desktop -- \
  --city modelica/Rumoca/Worlds/City/Resources/Visualization \
  "$preview" "$presentation" "$runner"
```

W/S select forward or backward walking, A/D turn, V cycles orbit and FPV,
R respawns, and Space pauses. Drag to orbit and scroll to zoom.

The window title shows display updates per second and simulated seconds per
wall-clock second. Set `RUMOCA_BEVY_TIMINGS=1` to log average terrain sampling,
runner round-trip, and pose application times. The simulation worker publishes
20 ms frames on its own clock. The renderer reads the latest frame for display.
Use the existing CUDA preview configuration with
`RUMOCA_AGIBOT_SUBSTEPS=4` for 5 ms physics steps.

## Browser HUD

The Bevy HUD also builds as a WebAssembly module. Use the preview server's
`--bevy-hud` option to serve the module in both Ocean and City.

```sh
wasm-pack build examples/bevy-world --release --target web \
  --out-dir target/bevy-web --out-name bevy_hud \
  --no-default-features --features web
```

The output directory is relative to the example crate unless an absolute
path is used. Select **Bevy** in the **HUD** picker. The browser retains the
world session and consumes the action messages from Bevy's UI systems.
