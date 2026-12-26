# Rumoca Sim request tracker

Updated 2026-12-26. Checked items have a repeatable check or a confirmed result. Open items include work that is implemented but still needs verification.

## Crate migration roadmap

**Current priority** — unify the native and browser interfaces through Modelica. Keep the simulation API headless and let View, Lab and the optional Bevy adapter use the same declarations.

Rumoca Sim is the standalone player shipped by `rumoca-view`. The existing `rumoca-sim` library keeps its name and public execution API. Rumoca Lab embeds the same player. See [package responsibilities](docs/dev-guide/src/runtime/gui-overlay-proposal.md#ownership-and-dependency-direction).

| Rust crate | Starting point | Completion check |
| --- | --- | --- |
| `rumoca-sim` | Existing runtime, solver selection, scheduled execution, FMI, snapshots and traces | Run a prepared model without a display. Existing callers keep working. |
| `rumoca-view` | Shared player, window and portable presentation code | The same Rust library drives native and web. An attached client can display a single committed frame without compiling or stepping. |
| `rumoca-lab` | A native consumer of View | Embed View alongside the editor, compiler, diagnostics, experiments and training. A failed build leaves the last good session alive. |
| `rumoca-bevy` | Plugin and host example | Embed in a Bevy application with its own clock. Test scene presentation, rendering and collision adapters independently. |

- [ ] **1. Stabilize the execution boundary.** Retain the headless API. Specify the capabilities, clock owner, typed commands, acknowledgments and committed snapshots that clients exchange. Prove repeatable step, reset, attach and detach.
- [x] **2. Extract View.** Standalone player, display host and shared presentation live in `rumoca-view`. Lab and Bevy depend on View. Only local execution requires `rumoca-sim`.
- [ ] **3. Deliver Rumoca Sim.** Use View for the native player and `/sim/`. Restore launch, scenes, Ocean controls, input and audio. Keep Three.js compatibility while migrating.
- [ ] **4. Embed View.** Add Lab authoring and attach Jupyter, JupyterLite and VS Code clients. Check that an external controller can own time, advance once and detach without stopping its simulation.
- [ ] **5. Verify the optional plugin.** Exercise the renamed `rumoca-bevy` plugin in the independent engine example and confirm that both standalone products build without Bevy.

The authoring API stays in Modelica. `Rumoca.GUI` supplies the interface, `Rumoca.Rendering` supplies scene and shader math, and the proposed `Rumoca.Audio` package describes sound sources and triggers. Keep device hooks in View and existing input libraries. No separate Rust GUI crate is planned.

## GUI acceptance checklist

[Design, ownership and review](docs/dev-guide/src/runtime/gui-overlay-proposal.md) · [Ocean task inventory](docs/ocean-world-todo.md)

- [x] **Baseline.** Run the same Modelica display dialog on desktop and in the browser. Switch between software and GPU painting. The prototype still has hard-coded dialog structure.
- [ ] **1. Separate the viewer.** Put the standalone Rumoca Sim player in `rumoca-view`. Keep `rumoca-sim` headless. Check that the attached viewer has no compiler, solver, editor or Bevy dependency. Keep existing launch paths working.
- [ ] **2. Make the interface declarative.** Define defaults, extensions, layout, typography, themes, instruments and bindings in `Rumoca.GUI`. Validate IDs, ownership, roles, ranges, units and ports. Export one versioned description. Change order, labels and choices in a second dialog without changing host code.
- [ ] **3. Share interaction and painting.** Check Apply, Cancel, Escape, focus and capture, text and accessibility, touch, high DPI and resizing. Test CPU and GPU drawing independently of the scene. Recover from device loss without losing edits.
- [ ] **4. Close the control loop.** Exercise a command and readout locally and with a notebook. Check generation, authority, acknowledgment, reset, detach, reconnect and replay. Release held inputs and stop audio. Reuse the contract for a composed model, co-simulation and multiplayer.
- [ ] **5. Restore Ocean.** Start with the full timing history and chart imagery. Cover real spawns, progress and retry, training, vehicle controls, cameras, weather, water, audio, graphics, shortcuts, racing, helm, sensors and missions. Retire each old panel only after its replacement passes.
- [ ] **6. Prove reuse.** Replay the same actions and observations on desktop and web. Inspect screenshots and moving parts for Ocean with RDD2, then another world and vehicle. Expand to the catalog, renderer choices and optional Bevy integration.
- [ ] **7. Embed in Lab.** Edit and compile, navigate to a diagnostic, repair the model and swap the session. Keep a good run alive on build failure. Test lightweight Jupyter and VS Code attachments.
- [ ] **8. Qualify releases.** Test Linux, macOS, Windows, browser and mobile. Measure cold start, bundle size, memory, idle work, input latency, dropped frames and p50/p95/p99 frame times. Check 60 FPS and 10× simulation speed separately and together on named hardware.

### Verification log

- 2026-12-26. The CPU dialog redraws changed control regions. The resize test compares incremental frames against full redraws, including theme, scale and buffer replacement. In a Linux browser test with the frame counter on, a 1920 × 1080 viewport reached 59 FPS in Firefox and 48 FPS in Chromium. Full-screen theme changes and moving simulations need separate measurements.

- 2026-12-26. `cargo xtask verify gui` runs the View tests, including 120 resize and text-scale cases and four software-rendered screenshots. The same check is in the Linux, macOS and Windows workflow.

- 2026-12-26. The seven Modelica control panels, 38 shared actions and display form compile to typed Rust in View. The existing browser HUD imports a generated module. An Ocean RDD2 session prepared with only a control flag and entity ID matched all 13 native outputs in Wasm. GUI descriptions no longer use JSON.

- 2026-12-26. A [fresh checkout exercise](docs/dev-guide/src/runtime/entity-controls.md) added the RDD2 battery readout with no renderer edits. The Ocean launch matched in native and Wasm at five sample times and after reset. The session checker now fails on strings thrown by Wasm.

- 2026-12-26. The display options prototype runs with three themes, text sizing and a frame counter. Chromium ran the F-16 JupyterLite notebook through all 14 code cells and seven plots. The notebook uses its existing viewer. Integration with the shared viewer is still open.

## Ocean interface and motion

- [ ] Restore the original performance timeline on both hosts, including per-thread work, frame budgets, peaks over time, freeze, clear and timing detail.
- [ ] Match Ocean's harbor hover, island pad and Boston Whaler 190 helipad poses. Show the committee boat and animate RDD2's propellers from the motor state.
- [ ] Check each original Ocean panel and shortcut against the shared Modelica interface on both hosts, with screenshots and interaction tests.

## Collision and spawn verification

- [x] Reproduce the old OceanFlight input mismatch with 317 deck solids and 38 trunks. Verify the compatible flight build at the committee pad using the web Modelica ray renderer.
- [ ] Stabilize the Modelica component and placement APIs first. Test source compatibility and document identity, frames, units, link ownership, motion, materials and filtering.
- [ ] Discover declared MultiBodyLie shapes at assembly, including links and compound bodies. Register fixed objects and batches in the same world ECS. Keep moving, prescribed and fixed origins distinct.
- [ ] Route the existing contact kernel through the world collision system. Share geometry and avoid applying loads twice. Check parked vehicles, floating landings, wings after detachment and terrain.
- [ ] Index fixed scenery, filter moving pairs and remove the whole-island requirement from drone input. Test overflow, dense rocks, and 1,000 independent marbles against exhaustive reference pairs.
- [x] Exercise 22 catalog entities at all 27 spawn points in 10 worlds. Both hosts passed 594 placement checks each, including both RDD2 pads. Keep disconnected combinations selectable.
- [x] Distinguish placement from simulation. The 21 built-in entities have 156 supported world pairs. Six worlds lack water for nine marine entities. AgiBot uses a separate local policy runner.
- [x] Type-check the 240 standalone system and world combinations. Check balance in OpenModelica and use the environment without the wind tunnel or tow tank rig for independent placements.
- [x] Save and reopen all 396 placements with the required world services in solo and multiplayer modes.
- [ ] Step every supported placement and system variant with the Rust runtime. Check initial pose, quaternion, elapsed time and telemetry.
- [ ] Verify old flight runtimes and check motion and contact separately from launch.
- [ ] Add opt-in sleeping for connected groups of dynamic rigid bodies. Keep settled groups queryable. Wake the group on impact, moving support, changed forces, controls or constraints. Preserve sleep state across save and replay. Test 1,000 resting marbles, a parked vehicle and a moving deck against the always-awake run.
- [ ] Keep Ocean peer contacts local to each vehicle. Test for duplicate applied loads, delayed samples, and momentum drift. Check the separate drone-to-deck reaction path.
- [ ] Compare matching scenes with Avian, MuJoCo and Rapier. Report correctness, time step, timing distributions and memory for collision queries and dynamics separately. Check high-speed impacts, rest and wake-up.

## Shared simulation and hosts

- [x] Generate the launcher and the Controls, Instruments, Settings and Menu tabs from the Modelica GUI definition.
- [x] Package the F-16 control lab, Modelica notebooks and the Python wheel for JupyterLite.
- [ ] Compare native and web RDD2 flight with the island, pier and weather station in view.
- [ ] Track the remaining Ocean and notebook checks in [Ocean World requests](docs/ocean-world-todo.md).

- [x] Generate the web and native launcher controls from Rumoca.GUI.Launcher with Jinja. Link both to Training. Test labels, keys and dialog navigation.
- [x] Use the browser’s Trystero discovery and WebRTC data channels from native Rust. Verify bidirectional poses, directory, disconnect and rejoin between the two hosts with a local relay.
- [x] Offer every entity at each spawn. Rank suggestions by any/all/none tag groups. Allow unmatched pairs with a disconnected status.
- [x] Discover RumPakCities and drive the Defender 110 on Washington Street with the native Modelica runtime. Verify steering, braking, camera and real vehicle speed.
- [x] Apply the six Modelica link poses to the Defender wheels and dashboard. Honor GLB instance transforms for trees and windows on Washington Street.
- [ ] Cover all Indianapolis spawn points, streamed scenery, building contacts and browser discovery.
- [x] Use the fixed-wing example rig for the Sport Cub S2, scaled to the plant span.
- [ ] Replace missing model boxes across the catalog.
- [x] Load native AgiBot city meshes and the actor editor without substitute boxes. Use glyphs supported by the bundled font.
- [x] Rename the character entity to Actor, retain Walker and Rider roles, and open Character Studio from the picker before spawning the edited character.

- [ ] Audit every standard world, entity, standalone component, and system for ECS ownership and compatibility. Cover alternate adapters, partial classes, sensors, and launchable pairs. Share field sampling, poses, and discovery.
- [x] Switch between Three.js, Bevy and Modelica raster and ray tracing in the web City scene. Drive the Defender with the native Modelica renderer and switch modes with F6.
- [ ] Check the same four modes across all launchable scenes and rebuild the browser modules in CI. Prefer Modelica for behavior, collision and visuals, Rust for host tools. Minimize handwritten Three.js, C and Python.
- [ ] Remove the generated C → Wasm export and exercise direct FMI-LS Wasm packages across both hosts, including continuous dynamics. Keep independent native FMI targets.
- [ ] Give LunCoSim a Bevy 0.20 plugin with stable entity IDs, shared commands and complete snapshots. Run an identical multi-vehicle join, leave and rejoin trace in both hosts. See issue #1109.
- [ ] Keep Bevy integration optional. Check independent renderer and collision adapters with an existing host clock, scalar FMI ports, mixed collider handling and an unchanged host UI.
- [ ] Document one-model simulations, co-simulation, component and system ownership, multiplayer, viewer integration and the Bevy plugin in the developer guide.
- [x] Refresh all 32 world and entity thumbnails, including the optional Cities pack.
- [x] Open the same saved Modelica session in the native host and the direct Rust Wasm worker. Verify Defender motion and reset on the Farm and Actor motion in City.
- [x] Verify AgiBot forward motion in both hosts with the local SONIC runner.
- [ ] Check the standard controls, animation and reset for every connected model on both hosts.
- [ ] Finish the Wreck and Ocean extraction. Keep general math in Rumoca, reusable ECS types in the standard pack and local scenery in the world.
- [ ] Check RealSense D415, D435 and D457 tags and mounts, Livox lidar, PTZ and imaging sonar. Keep abstract sensors as components or systems.
- [ ] Replace the Agibot-specific Python MJCF importer with reusable Rust, preserve model geometry and expose the optional lidar independently of wrist cameras.
- [ ] Keep F16.mo as the flyable model, leave the Euler reference for Stevens and Lewis comparisons only. Verify horizon-level chase camera, surface motion and roll damping.

## Purdue and F-16

- [ ] Match the supplied MSFS 2024 views in flight, over water, above and inside clouds, on final, takeoff and parked. Compare fresh screenshots and share a runnable local preview.
- [ ] Sustain 60 FPS and 10× physics separately. Recheck worker overruns, loading progress, performance timeline history and cloud updates on desktop and mobile.
- [ ] Improve cloud depth, banding, grain and seams, haze, cockpit shadows and light, dense varied trees, grass, water reflections, distant terrain edges, asphalt texture, wear and cracks.
- [x] Runway and river corruption in the high-altitude screenshots cleared after refresh.
- [ ] Refine F-16 silhouette, canopy, paint, panel detail, vents, gear and intake. Curved intake and splitter are in the current preview.
- [x] Automatic leading-edge scheduling, gear-linked trailing flaperons, speed relief and alternate extension. Check both Lie and Euler in check-f16-contact.mjs.
- [ ] Verify visible motion from outside, full differential roll mixing and failure behavior. No separate validated leading-edge aerodynamic tables yet.
- [ ] Verify close-range heat distortion, subtle shake and rumble, muted and reduced-motion behavior, and parity across backends.
- [x] Compare zero throttle with cutoff, check gear and flap drag. At 7° mean angle of attack, Lie covered 7.29 NM clean, 9.43 at idle and 6.03 with gear and automatic flaps over a 5,000 ft drop. See check-f16-flight.mjs and F16ConfigurationLoads.mo.
- [ ] Check idle thrust, engine-off parked startup, parking brake, nosewheel steering, trim, rollover stability, stopping distance, speed brakes, grass drag, ditching and no taxi over water in the browser. Both contact tests stopped from 140 kt in 825 m.
- [ ] Verify static building collision, efficient compound aircraft contacts, independent wing, stabilator and fin loss with asymmetric loads, detached-piece settling, hard crash, explosion clipping and forced respawn.
- [ ] Verify HUD and MFD ILS guidance, IR label, tower voice replacement, P pause, shift trim and camera controls across worlds. Keep approach and above-cloud launch links.
- [ ] Retain answers and reference checks for engine-off glide, nosewheel steering, F-16 ceiling and airliner cruise altitude in flight documentation where useful.
