# Add a vehicle readout

Start in the vehicle's Modelica package. A readout pairs a public model output with a display format. The native and browser players use that same pair. Run the commands below from the repository root.

## Choose the RDD2 model

Use `Flight` for the continuous airframe with the sensor and controller interfaces.
For interactive play, `InteractiveFlight` holds pilot inputs, wind and terrain for
40 ms at a time. Inside that interval the pilot reference runs at 100 Hz,
guidance at 200 Hz and rate control at 1,600 Hz. Midpoint integration advances
the plant at each rate tick. Between exchanges, the renderer reads cubic
interpolants of position and unwrapped shaft angle, with velocity and shaft
speed taken from their derivatives. A command arriving between exchanges can
wait up to 40 ms of simulation time. [InteractiveFlightChecks](../../../../modelica/packs/RumPakStd/Entities/Rdd2/Test/InteractiveFlightChecks.mo)
compares both models on the same timed inputs, including disarm and water impact.

## Launch in Open Ocean

Choose **Boston Whaler 190 helipad**, **Island helipad** or **Island beach**
to start on the skids. Press **E** to arm and hold **↑** to climb. **Harbor launch** starts
in a powered hover over water. The committee boat is stationary in this scenario.

[DroneFlight](../../../../modelica/packs/RumPakStd/Worlds/Ocean/DroneFlight.mo)
uses the world's collision boxes to determine whether a platform supports the
aircraft. The skids and height readout use the same surface.
[OceanLandingSites](../../../../modelica/packs/RumPakStd/Tests/OceanLandingSites.mo)
checks the deck and beach heights, motor state and takeoff.

## Follow the RDD2 battery

1. [Battery.mo](../../../../modelica/packs/RumPakStd/Entities/Rdd2/Battery.mo) estimates current from the four rotor speeds and avionics. The plant integrates this draw to produce a fraction from 0 to 1.
2. The launcher uses [InteractiveFlight.mo](../../../../modelica/packs/RumPakStd/Entities/Rdd2/InteractiveFlight.mo). It exposes the same `stateOfCharge` as [Flight.mo](../../../../modelica/packs/RumPakStd/Entities/Rdd2/Flight.mo) and its continuous [Telemetry](../../../../modelica/packs/RumPakStd/Entities/Rdd2/Telemetry.mo). [Ocean's DroneFlight](../../../../modelica/packs/RumPakStd/Worlds/Ocean/DroneFlight.mo) specializes the start position and environment.
3. [Controls.mo](../../../../modelica/packs/RumPakStd/Entities/Rdd2/Controls.mo) converts the observation to a percentage for display.

```modelica
parameter Readout battery(
  outputName="stateOfCharge", label="Battery",
  factor=100, displayUnit="%", precision=1);
```

A fraction of `0.625` should appear as **Battery 62.5%**. Conversion belongs in the readout. The model still exposes a dimensionless fraction to controllers.

## Change the panel

Edit the [GUI records](../../../../modelica/Rumoca/GUI/package.mo) for shared behavior or a pack's `Controls.mo` for one vehicle. A `Control.id` identifies an input. A `Readout.outputName` identifies an output. Use the names on the scenario, including inherited declarations. Use `extends` for shared controls as the [powerboats](../../../../modelica/packs/RumPakStd/GUI.mo) do.

```sh
cargo sim-gui --entity Rdd2
cargo sim-gui --check
cargo test --locked --manifest-path crates/rumoca-view/Cargo.toml --no-default-features
```

The [generator](../../../../crates/rumoca/examples/sim_gui.rs) uses this checkout's compiler. It reads only GUI and control declarations, so it works without the Modelica Standard Library. [The entity template](../../../../packages/sim/gui-controls.rs.jinja) compiles the flattened records into [the View panel](../../../../crates/rumoca-view/src/generated/rdd2.rs). A session identifies the entity and its control availability. Native, Wasm and Bevy all use the same typed panel and bind it against the actual session inputs. Commit the generated code with its source. Run `cargo sim-gui` without an entity to pick up new panels and refresh shared actions, the display form and launcher.

## Add a map to a world

The map follows the world’s east and north axes in metres. Add a `Rumoca.GUI.ChartLayer` to `RumPakStd.GUI.Charts` and set its qualified world and bounds. The top left pixel is west, north. Set `span` to the width of the local area you want to see when following a vehicle. For an ocean with sea level at zero, `bathymetry=true` shades the seafloor by depth. A world without an image still shows the live position and numbered spawn points on a grid.

For example, regenerate the Ocean chart from the meshes already in the pack.

```sh
cargo sim-gui
cargo run --release --locked --manifest-path crates/rumoca-view/Cargo.toml --no-default-features --features chart-tools --example world_chart -- Ocean
```

The tool combines the world’s static GLBs in `Resources/Visualization` into `chart.png`. Omit the world name to rebuild every standard chart. Keep the image alongside its source meshes. Both hosts load it on demand. Use **Fit all** to verify every spawn, then **Follow** to inspect a known landmark while moving.

## Check a live session

Build the compiler and player from the same revision. Install MSL 4.1.0 and put its parent directory on `MODELICAPATH`. Use a fresh directory for prepared sessions so the test selects the model you just built.

```sh
cargo build --locked -p rumoca
node modelica/packs/assemble-library.mjs target/gui-library --builtin
cargo run --locked --manifest-path crates/rumoca-bevy/Cargo.toml \
  --features desktop --bin rumoca-bevy -- --world Ocean --entity Rdd2 --spawn launch \
  --modelica target/gui-library --rumoca "$PWD/target/debug/rumoca" \
  --prepare-session target/gui-sessions
```

This command prepares a session without opening a window. The browser player requires the `wasm32-unknown-unknown` Rust target and the `wasm-bindgen` CLI version pinned by the player.

```sh
cargo build --locked --release --lib --manifest-path crates/rumoca-view/Cargo.toml \
  --no-default-features --features browser --target wasm32-unknown-unknown --target-dir target/gui-wasm
wasm-bindgen --target web --out-dir target/gui-player \
  target/gui-wasm/wasm32-unknown-unknown/release/rumoca_view.wasm
node packages/sim/check-session-pack.mjs "$PWD/target/debug/rumoca" \
  target/gui-sessions target/gui-player --match Rdd2 --report target/gui-report.json
```

The comparison checks initial values, a step and reset. A passing report includes elapsed simulation time and the number of outputs. A Solve schema mismatch means the prepared model and the player need rebuilding together.

## Try the contributor exercise

Change the battery label to `Charge` and the precision to zero. Find the declaration without editing a renderer. Confirm that `--check` catches the stale projection, regenerate, and verify the new format on the shared panel. Revert the two edits and regenerate. For a new measurement, also compare sampled values in both players after stepping and resetting. The legacy Ocean telemetry display follows its own path until its migration is complete.
