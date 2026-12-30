# Rumoca Lab to-do list

Keep a separate result for each host. A checked box requires a result for the stated scope. **Preview** means available to try in a local build. **Check** means an implementation exists and needs further evidence. **Open** means work remains. See the [Ocean checklist](ocean-gui-checklist.md) for the individual old controls and test scenarios.

## F-16 and Purdue Airport

- [x] F01 · **Preview**. Bring the seat, seat pan, yellow pull between the legs, instrument reach and pilot eye closer to the photos. Open the hood and inspect clearance from the side.
- [x] F02 · **Preview**. Recessed the hinge pin, extended the fixed quarter glazing down to the sill and checked the lift arm, hood and rear glazing at 101 positions. Inspected the open and closed joint from both sides.
- [ ] F03 · **Check**. Replace the large side buttons with small physical toggles, guarded controls, knobs, placards and real functions. Restore console textures in raster mode. Detail the seat, webbing, oxygen bottle and OXYGEN lettering on the left.
- [x] F04 · **Preview**. Put black cursive Cogni on the opening rail and remove the duplicate plaque.
- [ ] F05 · **Open**. Add the left recessed cannon opening, metal surround, two vents and correct ejection seat warning. Check solo and armed models.
- [x] F06 · **Preview**. Both sides carry the outlined rescue arrows, button cover, instructions and stencils above the strakes. Checked the angled side views of the rebuilt model.
- [x] F07 · **Preview**. Set the fan farther back and make a continuous ivory duct over the nose well. Inspect the lip, strut, ramp, fan and wheel clearance.
- [ ] F08 · **Check**. Use curved gear doors that follow the belly, narrow flush seams and working hinges. Check stowed, extended and in transit.
- [ ] F09 · **Open**. Add wing and spine panel lines, covers, fasteners, service marks, insignia and realistic underside details to the common asset.
- [ ] F10 · **Open**. Improve paint sheen, weathering, canopy reflections and exposed metal. Verify relief and roughness in Three.js, Modelica ray and raster, and native Bevy. Compare with supplied photographs.
- [x] F11 · **Preview**. Remove angular vapor cutouts. Add swept wing-root vortex wisps and a soft high-load blanket distinct from the temporary near-Mach-one cone. Check front, rear, side and top.
- [ ] F12 · **Open**. Fix the raster view through clouds, speckling around the canopy and visibility of nearby paint. Compare identical poses across renderers.
- [x] F13 · **Preview**. Limit cockpit zoom-out by both dimensions. Keep authored neutral view, head movement and immediate reversal. Browser camera tests passed at five aspect ratios.
- [x] F14 · **Preview**. Both runways now use the same cracked asphalt, aggregate and patchwork in the airport model. Checked the ground view in Three.js and Bevy, with the original geometry, paint and aerial imagery intact.
- [ ] F15 · **Check**. Fly an armed aircraft or watch a 2 versus 2. Expose the choices, verify inputs, actual mounted stores, effects and sound in the match.
- [x] F16 · **Preview**. Captured the live Bevy WebGPU swap chain at Purdue from the cockpit and chase view. Disabling WebGPU kept Three.js active with a notice. Restoring it and switching twice reused one Bevy canvas.
- [x] F17 · **Preview** in Three.js. Verified with two library tracks. Put a physical cassette deck beside the seat. Press it to open the radio. Tie the two reels and the depressed Play key to real playback. Verify pause, resume, stop and track changes.
- [x] F33 · **Preview**. Removed the separate tape camera. Retain only Follow and Cockpit. Open the radio from the physical player or menu.
- [x] F40 · **Preview**. Inspected the two recessed footwells and suspended pedals beside the central pedestal from the pilot's seat.
- [ ] F38 · **Check**. Reduce the airport lighting from altitude and off-axis at night. Keep approaches legible and check directional runway end colors.
- [x] F39 · **Preview**. The ray sky samples the star map without radial streaks near the poles. Checked the night sky overhead and at an oblique angle with stars still visible.
- [ ] F37 · **Check**. Let the jet plume light the nozzle, airframe and pavement at night. Compare idle, dry thrust and afterburner with the same exposure. Check falloff away from the ground.
- [x] F35 · **Preview**. Checked runway lighting at sunset and night in Modelica ray and Three.js. The pavement texture stays visible under the beams. Native lights use the same Modelica beam response.
- [x] F36 · **Preview**. Checked head-on, side and rear views in Three.js and Modelica ray. The glare now uses the airport’s logarithmic depth buffer in Three.js. Tests cover depth, the unlit state and switching renderers.
- [x] F34 · **Preview**. Define flight displays, page logic, formatting and controls in Modelica with Rumoca.GUI. Check that both hosts consume the same generated output, with device-specific drawing and inputs isolated.
- [ ] F27 · **Check**. Slope the fixed tail shoulders and the closed brake faces down from the exhaust to each stabilator. Compare from directly behind and at a rear three-quarter angle.
- [x] F31 · **Preview**. Inspected the smooth forward bow, continuous seal and blended lower canopy rim from above, below, ahead and both sides in Three.js.
- [ ] F32 · **Open**. Verify deck picks, audio and animation in Modelica raster and ray, browser Bevy and native Bevy. Support streams without a reported duration.
- [ ] F30 · **Check**. Wire the angle-of-attack tape on the dash to live flight data. Check units, range, direction and matching behavior in each renderer.
- [x] F29 · **Preview**. High quality rendering keeps the HUD symbols and moving tapes legible. Checked the powered cockpit in Three.js and Modelica ray mode.
- [ ] F28 · **Open**. Check the washed-out white exhaust in jet768 and the dark idle nozzle in the rear photo across engine settings.
- [x] F26 · **Preview** in Three.js. Lay a pair of wired headphones beside the deck, with pads, adjusters and a cable plugged into it.
- [ ] F18 · **Check**. Close the hole exposing the folded wheel from below and make the intake shoulders blend into the body. Recheck inverted.
- [ ] F19 · **Check**. Separate each main gear drag brace from its shock strut, add the nose gear rear support, hydraulic fittings, brake lines and brackets. Verify articulation.
- [ ] F20 · **Check**. Detail the paired taxi and landing light housings with recessed optics, fasteners and cooling fins. Test lights lit and dark.
- [ ] F21 · **Check**. Compare the rear silhouette, tailplanes, nozzle and curved bays at ground height.
- [ ] F22 · **Check**. Blend the stabilator roots and give both sides downward anhedral. Rebuild the speed brakes as flush split panels with detailed inner faces. Check open, closed and control movement.
- [ ] F23 · **Check**. Match the weight, angular cuts, size and spacing of the reference SW lettering with IN on both sides of the fin.
- [ ] F24 · **Check**. Recreate the supplied airborne photograph and compare a matching rendering of the shared aircraft. Match camera, clouds, localized paint discoloration and the sunlight on the nozzle and canopy.

- [x] F25 · **Preview**. The F-16 rebuild preserves its Blender scene and GLB with 18 textures. Checked 101 gear poses, the Modelica rig, surface finish and visual effects. The entity directory contains declarative data, Modelica and assets.

- [x] F41 · **Preview**. Reduce cold start time for a four-pilot flight and report preparation progress during loading.
- [x] F42 · **Preview** in the browser. Use only the lower-left Players panel, including follow, names and status.
- [x] F43 · **Preview**. In an armed game, the Stores page has GUN and MSL controls. A virtual Xbox pad in Three.js reduced ammunition from 500 to 413 with RB and from six stores to five with LB. X and B each consumed one countermeasure. A physical gamepad still needs a hands-on check.

- [ ] F44 · **Check**. Show component damage on each aircraft, including smoke, impact marks, engine effects and surface loss. Preserve state through camera changes and clear on reset.
- [ ] F45 · **Check**. Verify visual release and flight of mounted stores, visible cannon bursts and hit feedback in the simulation. Check both pilots and observers.
- [ ] F46 · **Check**. Attach the existing launch, firing and impact audio to simulation events. Verify playback, levels, spatial falloff, mute and reset.

- [ ] F47 · **Open**. Model the HUD combiner with polished thickness, rounded corners, glass reflections and refraction at the rim. Check forward visibility and oblique views.

- [ ] F48 · **Check**. Derive a short damped impact response for the view in Modelica. Apply it only to the hit aircraft, clear on reset or pilot switch, and leave physics and user camera orientation intact.

- [ ] F49 · **Open**. Smooth the underside from the intake around the closed bay doors into the rounded aft body. Move the ventral fins forward toward the wing trailing edge. Compare the clean belly silhouette against the overhead pass reference.

- [ ] F50 · **Check**. Keep the scene and event clock running after a result. Cut outside on loss, show the aircraft breaking apart and then follow the survivors. Keep the result stable and support Rematch.
- [ ] F51 · **Open**. Keep instrument strokes readable at Low, Balanced and High even at wide zoom and 130% browser zoom. Use the High screenshot as reference.
- [ ] F52 · **Open**. Show contacts on the moving map and a red lock cue on the HUD in explicit matches. Check acquisition, release, loss, pilot changes and ordinary flights.
- [ ] F53 · **Open**. Give lock and incoming alerts distinct sounds with incoming priority. Verify that they stop on disengagement, mute, pause, loss and match end.
- [ ] F54 · **Open**. Show a short response to bumper presses, including blocked input, and make the active pilot and spectator state clear.

- [x] F55 · **Done**. Fit the moving canopy skirt flush around the entire cockpit opening, including the nose. Raise the rescue instructions clear of the wing root, align the side probes with the nose and center the arcade fitting in its recess.
- [ ] F56 · **Open**. Match the wingtip view and cabin sound of [the launch at 12:01](https://www.youtube.com/watch?v=QmbI9tZveVE&t=721s). Check the short puff, flash, rail departure, narrow plume and receding trail.

- [ ] F57 · **Open**. Give approaching missiles a visible hot point, short bright exhaust and separate fading smoke. Check at distance, in daylight and at night. Refine the mounted store finish and wingtip fitting against the still.

- [ ] F58 · **Open**. Draw two green rings and cross hairs with a pulsing acquisition tone, then red rings and a steady lock tone. Keep the marker on the projected contact.
- [ ] F59 · **Open**. Show a short impact flash and lingering smoke at the hit point. Detach the affected wing on severe damage and carry flames and a smoke trail with the exposed root as the aircraft rolls.

- [ ] F60 · **Open**. Show local cannon punctures with chipped paint on the surface facing the impact. Keep them on the affected part through pilot changes and clear on rematch.
- [x] F61 · **Done**. Keep the tail code, serial, lettering, checkers and stripe on their painted fin and cap during a breakup.

- [x] F62 · **Done**. Reserve the steady tone for a sustained, centered game contact and silence it on loss.
- [x] F63 · **Done**. Offer Xbox X for chaff and B for flares in armed play. Keep the normal flight mappings elsewhere.
- [x] F64 · **Done**. Recess the four wing fittings. Check the saddles against both wing surfaces in Blender and inspect mounted aircraft from above and below in Three.js.

- [ ] F65 · **Check**. Sustain camera buffet while heavily damaged, intensify the initial shock and play a distinct cabin explosion. Respect reduced motion.
- [ ] F66 · **Check**. Anchor fire to the exposed wing stub and sweep it aft with airspeed. Keep an independent drifting smoke trail.
- [ ] F67 · **Open**. Keep high speed crashes and detached pieces above terrain. Account for the support surface of each fragment and settle it.
- [ ] F68 · **Check**. Compact the Players drawer. Show names and distance above other aircraft in third person.
- [x] F69 · **Done**. Restore unarmed spectator startup. Verified four simulated pilots with and without equipment.

### Current F-16 work

- [x] F70 · **Preview**. Checked all 30 metallic exhaust petals and seals at rest, idle and full travel in Three.js. Each has a separate ceramic liner. The glTF hinge axes and Modelica travel limit also drive the native joints.
- [x] F71 · **Preview**. The hood clears the instrument cowl and lift arm through full travel. Verified the closed outline head-on, in profile and from both forward quarters.
- [x] F72 · **Preview**. Give the canopy a view-dependent sky reflection and moving sun glint while preserving outward visibility and legible instruments.
- [x] F73 · **Preview**. Replace the black edges of the Purdue satellite chart and overhead map with wider imagery. Keep the local layer sharp and contacts registered through rotation and zoom.
- [x] F74 · **Preview**. Reconnect all flight displays by serving the button batching module. Load a runway session and check both MFDs, HUD and status panel.
- [x] F75 · **Preview**. The AOA pointer retracts below 20 kt. The VVI uses the full ±6,000 ft/min scale. Across 140 flight samples the 95th percentile difference from the measured climb rate was 8 ft/min.
- [x] F76 · **Preview**. Start an armed 2v2 on the runway or airborne. Keep player controls available during takeoff. Check red map aircraft, cockpit range and head-tracked symbols in F52 and F58.
- [x] F77 · **Preview**. In armed games allow an airborne player to fire without a lock. Verify one straight, untargeted shot per press, ammunition, effects and no automatic target acquisition.
- [ ] F78 · **Check**. COM2 channel 02 carries only the selected team. Serialize pilot calls, separate tower audio, allow retuning, and add steady background hiss during speech without clicks or bursts. Verify switching sides and rematch.
- [ ] F79 · **Open**. Make original radio exchanges more expressive using higher-graded Kokoro voices, a unique voice per seat, distinct warning and relief delivery, and brief replies. Use gender-neutral references throughout, including “I’ve got them.”
- [ ] F80 · **Open**. Give chaff and flares prominent, different release effects. Confirm successful releases in the cockpit warning voice and test simultaneous presses, depleted stores and spectating.
- [x] F81 · **Preview**. Profile and speed up the full aircraft, rebuild all eight placements and test 2v2 startup in Chromium and Firefox. Measure full and reduced aircraft separately in rendered 2v2 against the 20× target.
- [x] F82 · **Preview**. Select player and NPC fidelity independently for supported models, including individual team seats. Keep full-model-only vehicles clearly identified.
- [x] F83 · **Preview**. Keep executable authoring tools outside the entity folders. Verify packaged assets and regeneration after relocation.
- [ ] F84 · **Check**. Verify cracked pavement and streamed buildings around Lafayette and West Lafayette in the full Purdue world, including the native host.

- [x] F85 · **Preview**. Keep names, roles and COM2 presets aligned. Falcon uses 02 and Viper uses 03. Manual players retain their own team when watching another aircraft.
- [x] F86 · **Preview**. Use a single speech channel with playback completion, a gap, state changes, optional responses and cooldowns. Use eight original, gender-neutral, family-friendly scripts. Identify a lost teammate by callsign and save terrain banter for after the warning clears.
- [x] F87 · **Preview**. Render scripted calls on demand with browser WebGPU Kokoro, CPU backup and recorded fallback. Select My COM2 voice in Audio, default to Michael and keep voices unique. Verify fresh installs and switching settings.
- [x] F88 · **Preview**. Start the optional game with six mounted missiles and 500 rounds. Verify depletion in simulated time.

- [x] F89 · **Preview**. Label the COM2 speaker, add the player's “you” tag and use both callsigns at check-in. Use Heart as the default wingmate and offer a separate voice selector. Verified changing the wingmate to Puck in Chromium.
- [x] F90 · **Preview**. Add a Modelica green BRAKE warning on the glass and a status reminder. Confirm both respond to keyboard B. In an armed match, press and release gamepad A to take over the parked brakes. Tested the simulated gamepad path.
- [x] F91 · **Preview**. Put missile direction markers on the moving chart. Check an airborne game shot against the displayed count and map channels.
- [x] F92 · **Preview**. Compare public presentation references and track a diverted shot to the moving flare. Separate the game timers for visible exhaust, fading smoke and coast. Verify no damage on a flare burst.
- [x] F93 · **Preview**. Package the optional live voices on static hosts with a recorded fallback. Verify saved selections, local CPU and GPU modes and the recording-only build.
- [x] F94 · **Preview**. Make the exterior canopy catch low sunlight. Verify the glint at two rear-quarter camera positions in the Purdue sunset preset and check the pilot view. Native and browser render comparisons remain under F10.

- [x] F95 · **Preview**. Fit a reduced F-16 to the full Modelica loads. Compare held-out inputs, flight manoeuvres and real-time factors against the 100× target.

- [x] F96 · **Preview**. Three.js, High, 1280 × 720, RTX 3090, three 20× cockpit runs per case. Full medians were 19.98× on the runway and 20.18× airborne. Reduced medians were 20.11× and 20.06×. See the [benchmark](../../../../examples/benchmarks/f16_surrogate/README.md) for worker, startup, scene and software rendering results.
- [x] F97 · **Preview**. Publish repeatable fit, flight and rendered replay checks. Compare browser GPU and software runs and record all timings with renderer and solver settings.
- [x] F98 · **Preview**. Project helmet indicators with the common Modelica layout and verify off-axis tracking as the pilot turns their head.
- [x] F99 · **Preview**. Feed the native camera picture into the shared display. Check page switching and power cycling on the runway and inspect a takeoff in the native cockpit.

## Shared simulation and hosts

- [ ] S10 · **Open**. Measure and reach 20× real time with every controllable model. Compare prepared native and browser playback on the same placement with changing inputs and the same outputs. Report initialization, frame costs, drift and unsupported cases independently.

- [x] S11 · **Preview**. Enforce the Modelica public boundary through resolution and run `cargo sim-ecs` for entity and system compositions. Checked 87 classes and 100 declarations, including GUI signal references. Confirmed rejection of a hidden instrument signal.
- [x] S12 · **Preview**. Show fresh simulation updates per second alongside FPS and achieved real time in Three.js and native Bevy. Count at most one new state per draw. Tested a repeated state at 10 Hz and a fresh state on each 60 Hz frame.
- [x] S13 · **Native**. Measured frame delivery in Bevy with `--benchmark 12 --speed 1 --quality high --gpu-timings`. On a virtual 1180 × 760 display with an RTX 3090, the Ocean Hobie surrogate delivered 58.3 fresh states/s at 60 FPS after direct drawing and a two-sample queue. With `--uncapped` it delivered 59.9 fresh states/s.
- [x] S14 · **Replay**. Shared the world field directly and returned the velocity with each contact witness. Rebuilt one placement for each of 17 vehicles and replayed two seconds at 60 Hz. All 17 body and link pose checksums matched the baseline. Tested both a moving support and an empty floor.
- [ ] S01 · **Check**. Audit entities, components, systems and worlds for ECS ownership, remove special paths and compare placement, physics, controls and appearance between Three.js and native Bevy for the same vehicles.
- [ ] S02 · **Check**. Audit collision participation for all models. Keep batched terrain queries in the common collision system. Verify humanoid benchmarks and terrain contact independently.
- [ ] S03 · **Check**. Slow cloud evolution, track prevailing wind, verify the world atmosphere and explain the wind used by vehicle physics.
- [ ] S04 · **Check**. Support continuous zoom from a local view to orbital Earth and back. Compare the original Ocean viewer.
- [ ] S05 · **Check**. Enable right-stick azimuth and elevation across all views, show Xbox bindings when connected and handle disconnects.
- [x] S09 · **Done**. Keep entities declarative. Build tools, demos, previews and qualification scripts now live outside Entities. The automated ownership check passes. Continue checking handwritten host behavior.
- [x] S06 · **Preview**. Counted 11 world scripts in the standard pack. Five build assets and six serve Coastal Drive. No Ocean, entity or system scripts remain in the pack. The viewer has 29 city scripts. The inventory test checks these counts.
- [x] S07 · Rebase on main. Record upstream failures separately.
- [ ] S08 · **Check**. Clean up scratch and build outputs without breaking active previews. Measure space after verification.

## Model browser and common interface

- [ ] U01 · **Check**. Replace the landing page with the Modelica GUI model browser and keep search, sorting, tags, filters and advanced setup.
- [ ] U02 · **Check**. Keep a persistent, collapsible sidebar through entities, worlds, systems, Modelica library reference and shared audio. Test the reference link and deep links.
- [ ] U03 · **Check**. Select a model to configure a compatible world and spawn, or select a world to launch it empty. Distinguish project notices from model-specific credits and licensing.
- [ ] U04 · **Check**. Refresh every entity, world and system thumbnail. Use a consistent theme-aware backdrop. Inspect Bosch MIC IP fusion 9000i geometry, cannon round and changed models.
- [ ] U05 · **Check**. Persist a shared theme from the landing page through Lab and embedded panels. Verify separate native and browser preferences.
- [x] U06 · Remove the placeholder Lab crate and clarify the roles of View, Sim, VS Code and JupyterLab. Check the old command alias.
- [ ] U07 · **Check**. Document research on game and simulator interfaces including GTA VI and Flight Simulator 2024, guiding principles and visual comparisons. Separate replicated instrument panels from the shared shell.
- [ ] U08 · **Open**. Apply the spec in both hosts. Restore hierarchical menus, short navigation paths, controller focus, back behavior, physics and debug views, audio, radio, multiplayer and unobtrusive in-game controls.

- [ ] U09 · **Check**. Present a kid-friendly catalog. Offer controllable entities only, omit Game and internal items from search, categories, placement, and detail links in the browser and native picker. No reveal option.
- [x] U10 · **Preview** in the browser. Sort and filter the shared music library by genre while preserving playback, track credits, and links.

- [x] U11 · **Preview**. Show FPS in Graphics and performance or Instruments enables a small frame counter. The Performance timeline shows the state update rate and real-time factor. The requested speed has a separate selector. The rendered benchmarks measure the clock advancing across presented frames.

## Sport Cub S2 and McAllister Park

- [ ] C01 · **Check**. Replace the incorrect airframe with a maintainable blue and white Sport Cub model based on the reference photos. Check attitude, propeller, movable surfaces, gear and camera.
- [ ] C02 · **Check**. Use MultiBodyLie and shared ECS collision, verify taxi, throttle response, takeoff and control directions. Measure startup and low-speed performance separately.
- [ ] C03 · **Open**. Bring over the detailed McAllister Park scenery from bundle_web. Verify ground alignment, vegetation, paths, obstacles, materials and frame time.

## Open Ocean and Hobie 16

- [ ] O01 · **Check**. Complete the ECS migration and Modelica GUI. Check all 253 scenarios against the 540 original IDs, 56 selectors, unnamed actions, expandable panels and dynamic controls in the [detailed inventory](ocean-gui-checklist.md). Mark gaps explicitly.
- [ ] O02 · **Check**. Restore ocean visibility in Modelica ray and raster. Verify the surface, island and boat in Three.js and native Bevy.
- [ ] O03 · **Check**. Fix the trampoline changing opacity with angle and distance. Compare multiple views.
- [ ] O04 · **Check**. Haul and ease the mainsheet and jib. Restore hanging lines, model-driven rope physics and telltales. Test the inputs and physical response.
- [ ] O05 · **Check**. Restore physics views, force overlays, instruments, NPC spawning and removal with working controls.
- [x] O07 · **Done**. Retain meshes for hidden ECS scene actors. Verified the race buoy in an Open Ocean launch and in a clean catalog build.
- [ ] O08 · **Check**. Measure prepared session startup, avoid redundant work and report the stage actually in progress.
- [ ] O09 · **Check**. Trace the original Ocean actions, dynamic controls, overlays and readouts through the running hosts. Inventory each visible behavior separately, including modes behind the same switch.
- [ ] O10 · **Check**. Compare colored main falls and slack jib catenaries against the old rig. Verify end fittings, deck contact, port and starboard trim and feedback on both sails.
- [ ] O11 · **Check**. Inspect actual sail panels, battens, rudder and hull stations, rig joints, tension, applied loads, sampled water and wave fields in the physics view.
- [ ] O12 · **Check**. Compare cold and repeat startup with identical assets and measure unpacking, checking, binding, initial conditions and the first playable frame separately.
- [ ] O14 · **Check**. Keep markers on the thin telltale yarns, remove stray upper yarns, and keep the moving sail foot on the boom under sheet loads. Inspect both tacks.
- [ ] O15 · **Check**. Validate fidelity switching on the active boat and individual spawned boats. Preserve unrelated world, renderer and control choices.
- [ ] O16 · **Check**. Compare held-out helm and sheet response, speed, heel, heading, sail shape, line tension and cost. Report errors from both short transients and longer runs.
- [ ] O13 · **Check**. Train and benchmark a separate neural surrogate against the detailed Hobie 16. Compare held-out passages, both sail meshes, deck loads, trim and motion. Measure 100× playback with and without scene updates.
- [x] O17 · **Preview**. Replaced the 10 Hz surrogate with a 60 Hz model for the helm and fleet. Checked all 397 exported motion and sail channels over a 60 s replay. The isolated model ran at 147–167× in process. The initial complete native race took 25.7–28.8 s per simulated minute before drawing. The rendered three-boat browser run on High improved from 4.4× to 7.2× median across three runs with 20× requested. The speed target remains open.
- [x] O18 · **Preview**. Verified two wakes, spray and bow foam in Three.js and native Bevy. In the browser, a three-boat run on High showed about 59 simulation updates/s for hull, rig, wave field and wake. Tested the reduction of distant wave detail at wide zoom.
- [x] O19 · **Preview**. Switched the local Hobie through Medium, Low, Surrogate and Full in Three.js and checked the physics overlays. Launched the native surrogate directly with `--world Ocean --entity Hobie16 --spawn launch --fidelity surrogate`.
- [x] O20 · **Worker**. Grouped sea-level queries by hull and fleet boat. Compared a three-boat WebAssembly replay over 64 s with turns and sheet input. The 5,495 output values matched on each of 256 samples. Throughput measured over the last 62.5 s went from 9.83× to 10.41× without drawing.
- [ ] O06 · **Open**. Benchmark Hobie 16 and achieve 20× real time. Separate rendered frame rate from simulation rate and verify dynamics, collisions, waves and controls during a representative replay.
- [ ] O21 · **Open**. Preserve earlier foam across hull lifts, turns and touchdowns. Separate the two narrow hull washes from spreading wave crests and identify the near-field contours.
- [ ] O22 · **Open**. Compare sunset, water height, underwater silhouettes, spray and wake with identical input in Three.js, browser and native Bevy, Modelica raster and Modelica ray tracing.
- [ ] O23 · **Open**. Share hard sail, mast, stay, bridle and boom attachments across contact geometry and all fidelity levels. Restore bridle wind indicators and hang slack ropes from the block pins.
- [ ] O24 · **Open**. Extend seabed coverage outside the surveyed harbor and restore wind sectors, hull and course bearings on the Modelica compass.
- [ ] E01 · **Review**. Check every pack declaration and shared ECS interface, move enforceable rules into compilation and retain negative tests for failures.
- [ ] E02 · **Open**. Reject new handwritten viewer shaders and retire existing ones in favor of generated Modelica materials.
- [ ] E03 · **Open**. Compare EarthWorld volumetric cloud coverage against the UE 4.27 feature guide. Check appearance, visibility and cost across the supported renderers.
