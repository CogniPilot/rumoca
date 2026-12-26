# Rumoca Sim request tracker

Updated 2026-12-26. Checked items have a repeatable check or a confirmed result. Open items include work that is implemented but still needs verification.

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
- [ ] Complete the Ocean panel migration, verify both hosts with screenshots and keep every supported control reachable on mobile.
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
- [ ] Put GUI definitions and vehicle extensions in Modelica. Use one default layout and action contract across hosts. Evaluate Jinja generation and test equivalent actions and readouts.
- [ ] Bring Ocean navigation, settings, instruments, performance history and shortcuts to every world. Hide unavailable controls and keep touch, keyboard, and focus behavior consistent.
- [ ] Deliver lightweight Rumoca Sim using rumoca-view in native Rust and web Wasm. Share the launcher, worlds, assets, controls and telemetry. Support notebook and VS Code sessions without the editor or Bevy.
- [ ] Embed the same viewer in Rumoca Lab with source editing, compiler diagnostics, build and run.
- [ ] Extend Rumoca.GUI with responsive layout, fonts, themes and checked bindings. Exercise CPU and GPU drawing, keyboard, touch, focus and accessible semantics. Measure frame times and idle redraws.
- [ ] Share cross-platform input and audio adapters. Stop held actions and release audio on session exit.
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
