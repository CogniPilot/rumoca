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

In the native launcher or a [prepared browser session](#check-a-live-session),
choose **Boston Whaler 190 helipad**, **Island helipad** or **Island beach**
to start on the skids. Press **Shift+C** to arm and hold **R** to climb. **Harbor launch**
starts in a powered hover over water. The committee boat is stationary in this scenario.

In a prepared session, press **Start** on the gamepad or **Shift+C** on the
keyboard to arm or disarm. Use **Controls → Flight → Flight mode**, **Z** or
**D-pad ↑** to switch between **Position hold**, **Auto level** and **Acro**.
**D-pad ↓** cycles in reverse. Left and right change the camera. **F7** pauses.

Both sticks use the full Mode 2 range. The browser also displays two touch
sticks in Acro. Drag either stick independently and release it to center.

| Command | Position hold / Auto level | Acro | Gamepad |
| --- | --- | --- | --- |
| Climb or descend in position hold, adjust throttle in manual modes | R / F | W / S | Left stick up / down |
| Yaw left or right | A / D | A / D | Left stick left / right |
| Move forward or back, pitch in manual modes | W / S | ↑ / ↓ | Right stick up / down |
| Strafe left or right, roll in manual modes | Q / E | ← / → | Right stick left / right |

Releasing the sticks in position hold commands a stop. In auto level the drone
returns to level flight. In acro, centering the right stick stops rotation at the current
attitude. Both manual modes retain the throttle setting when the left stick
centers. Holding **Shift** in position hold builds up horizontal speed over
three seconds. Shift also gives full keyboard yaw travel.

In a prepared session, open **Controls → Flight** for battery voltage and base
station RSSI. The standalone Ocean build shows them in the first-person display.

The [Pages build](../../../../.github/workflows/ci.yml) uses `--ocean` without prepared sessions.
When a build includes both `--ocean` and `--sessions`, the
[launcher](../../../../packages/lab/viewer/launch-catalog.mjs) prefers the shared player
for each prepared spawn. A sessions-only build resolves old Ocean links to the catalog.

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

Both flight models expose `batteryVoltage` in volts and `baseStationRssi` in dBm.
[Battery](../../../../modelica/packs/RumPakStd/Entities/Rdd2/Battery.mo) uses the existing
charge state and motor load to estimate terminal voltage.
[RadioLink](../../../../modelica/packs/RumPakStd/Entities/Rdd2/RadioLink.mo) estimates
received signal strength from the distance to the launch point, with a one metre minimum.
The standalone Ocean [drone](../../../../packages/lab/viewer/drone.mjs) runs a separate
telemetry component and draws its [own instruments](../../../../packages/lab/viewer/instrumentation.mjs).

## Change the panel

Edit the [GUI records](../../../../modelica/Rumoca/GUI/package.mo) for shared behavior or a pack's `Controls.mo` for one vehicle. A `Control.id` identifies an input. A `Readout.outputName` identifies an output. Use the names on the scenario, including inherited declarations. Use `extends` for shared controls as the [powerboats](../../../../modelica/packs/RumPakStd/GUI.mo) do.

```sh
cargo lab-codegen --entity Rdd2
cargo lab-codegen --check
cargo test --locked --manifest-path crates/rumoca-lab/Cargo.toml --no-default-features
```

The [generator](../../../../crates/rumoca-lab-codegen/src/gui.rs) flattens the GUI records and uses [the entity template](../../../../packages/lab/gui-controls.rs.jinja) to derive each typed panel. Native, Wasm and Bevy bind it to the actual session inputs. Cargo generates Rust panels and evaluators under `OUT_DIR`. Browser builds generate the corresponding catalog, GUI and materials automatically. Run `cargo lab-codegen` before running browser tests directly, or `cargo lab-codegen --output target/sim-inspect` to inspect every projection. Commit the Modelica source and any template changes. `cargo lab-codegen --check` validates the projections and rejects tracked build outputs.

Give each adjustable command a `bank` to group it on both instrument panels.
For a switch that must be on before the command can take effect, set
`requiresInput` to the switch ID. Use `inhibitedBy` for a switch that must
be off. The input sampler and the panel both evaluate
[`Session.ControlGate`](../../../../modelica/Rumoca/GUI/Session.mo).
For example, the [F-16](../../../../modelica/packs/RumPakStd/Entities/F16/Controls.mo)
inhibits throttle while engine cutoff is active. A disabled command reads
zero and its control names the switch that needs attention.

## Add a map to a world

The map follows the world’s east and north axes in metres. Add a `Rumoca.GUI.ChartLayer` to `RumPakStd.GUI.Charts` and set its qualified world and bounds. The top left pixel is west, north. Set `span` to the width of the local area you want to see when following a vehicle. For an ocean with sea level at zero, `bathymetry=true` shades the seafloor by depth. A world without an image still shows the live position and numbered spawn points on a grid.

Run the [scene export](#build-the-standard-pack-scenes) to rebuild the charts from the worlds’ static meshes.

```sh
cargo lab-codegen --meshes-only
```

The exporter writes `chart.png` or `chart.jpg` in each world’s `Resources/Visualization` according to its `ChartLayer`.
Commit the layer declaration and source assets. The desktop build embeds the generated charts,
and the model browser and Standard Pack ZIP include them automatically.
Regional surveys named by `ChartBackdrop` remain separate source images.
Use **Fit all** to verify every spawn, then **Follow** to inspect a known landmark while moving.

## Build the Standard Pack scenes

The desktop player, model browser and Standard Pack release use Blender 5.1
to export the Cub S2, buoy, Hobie 16 and pilothouse sloop scenes. Blender
also builds the F-16 airframe, cockpit, match equipment and Purdue Airport.
The same build command uses Rust to generate the Bosch and RealSense cameras,
Livox lidar, wave basin and wind tunnel from their dimensions.
Install Blender and Python 3 with Pillow on your build machine. Place the
directories containing `blender` and the Pillow-enabled `python3` first on
`PATH`. The exporter also checks the usual macOS and Windows installation
folders for Blender.
CI uses Blender 5.1.1 with automatic script execution disabled.

Building the Standard Pack audio also requires FFmpeg with libopus, curl,
Node.js and npm. On the first build allow several minutes for speech synthesis
and network access to the pinned sources. The [F-16 recording guide](../../../../modelica/packs/RumPakStd/Entities/F16/Resources/README.md#com2-speech)
describes the cache and offline builds. The installed player needs none of
these authoring tools.

The desktop build embeds its exports. The Standard Pack ZIP contains the
finished GLBs and charts, so users can open the installed models without Blender.
For a local browser preview, run the same export from the repository root.

```sh
cargo lab-codegen --meshes-only
```

The command refreshes the ignored GLBs and charts in `Resources/Visualization` when
their sources change. Use `--output DIRECTORY` to export into a separate
tree. Panel generation and `cargo lab-codegen --check` work without Blender.

## Check a live session

Build the compiler and player from the same revision. Install MSL 4.1.0 and put its parent directory on `MODELICAPATH`. Use a fresh directory for prepared sessions so the test selects the model you just built.

```sh
cargo build --locked -p rumoca
node infra/modelica_models/assemble-library.mjs target/gui-library --builtin
cargo run --locked --manifest-path crates/rumoca-lab-bevy/Cargo.toml \
  --features desktop --bin rumoca-lab-bevy -- --world Ocean --entity Rdd2 --spawn launch \
  --modelica target/gui-library --rumoca "$PWD/target/debug/rumoca" \
  --prepare-session target/gui-sessions
```

This command prepares a session without opening a window. The browser player requires the `wasm32-unknown-unknown` Rust target and the `wasm-bindgen` CLI version pinned by the player.

```sh
cargo build --locked --release --lib --manifest-path crates/rumoca-lab/Cargo.toml \
  --no-default-features --features browser --target wasm32-unknown-unknown --target-dir target/gui-wasm
wasm-bindgen --target web --out-dir target/gui-player \
  target/gui-wasm/wasm32-unknown-unknown/release/rumoca_lab.wasm
node packages/lab/check-session-pack.mjs "$PWD/target/debug/rumoca" \
  target/gui-sessions target/gui-player --match Rdd2 --report target/gui-report.json
```

The comparison checks initial values, a step and reset. A passing report includes elapsed simulation time and the number of outputs. A Solve schema mismatch means the prepared model and the player need rebuilding together.

## Try the contributor exercise

Change the battery label to `Charge` and the precision to zero. Find the declaration without editing a renderer. Rebuild the player and verify the new format on the shared panel. Revert the two edits and rebuild. For a new measurement, prepare fresh sessions and compare sampled values in both players after stepping and resetting.
