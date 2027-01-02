# Ocean interface verification

Compare the original [Ocean viewer](https://github.com/CogniPilot/rumoca/blob/c277a9bf5b65ff546c90055af0f85bd98a1ed895/packages/sim/viewer/index.html) at `c277a9bf5` with the Modelica session hosts. Each range includes both named elements and everything between them in document order. The [inventory test](https://github.com/CogniPilot/rumoca/blob/main/packages/lab/test/ocean-checklist.test.mjs) lists the expected coverage of 540 IDs, including status elements and containers. It still reads the removed local viewer page, so treat these counts as historical. The checklist also covers the 56 selectors, controls without IDs, the behavior of the generated inspection view and [controls created at run time](#controls-created-at-run-time). Presence in this inventory says nothing about whether a control works. Also run [the general viewer checks](gui-overlay-proposal.md#restoring-the-ocean-interface).

**Open** means there is no result yet. **Gap** means a known difference needs work. **Partial** records a narrower check. Only mark **Pass** with a linked replay showing the action and the resulting observations on that host. Check keyboard, pointer and touch at desktop and compact widths where applicable. Use the same spawn, weather, inputs and simulation timestamps for a comparison. Include focus loss, error handling and a reset. Report timing separately from simulated time.

## Launch and recovery

| Test | Reproduce and compare | Original controls | Web | Native |
| --- | --- | --- | --- | --- |
| 01 | Choose solo, world, vehicle and a compatible spawn. Confirm the selected model, pose and view after launch. | `vehiclePicker`…`entryChoice`, `vehicleType`…`basinInfo`, `entrySpawnFields`…`entrySpawn`, `launchFleet`…`fleetLaunchStatus` | Open | Open |
| 02 | List, sort, join and host rooms. Exercise names, passwords, visibility, invitations and a rejected join. | `entryPlayerNameLabel`…`fleetPassword`, `fleetBrowser`…`fleetDirectoryStatus` | Open | Open |
| 03 | Pick a launch point on the entry map, zoom, fit, accept it or back out without changing it. | `entryMapOpen`, `entryMap`…`entryMapUse` | Open | Open |
| 04 | Track download and initialization, detect a stalled load or incompatible room and retry after failure. | `startupScreen`…`fleetProtocolWarning`, `loadProbe`…`stallWarning` | Partial, six load stages and retry after missing buoy repair | Open |
| 05 | Pause and resume, lose a vessel, respawn and return to the launcher. Check elapsed time and reset state. | `hudActions`…`play`, `resetSimulation`, `vesselLoss` | Open | Open |
| 06 | Open About and follow credits and license links. | `aboutOcean`…`aboutOceanTitle` | Open | Open |

## Panels, navigation and input

| Test | Reproduce and compare | Original controls | Web | Native |
| --- | --- | --- | --- | --- |
| 07 | Collapse telemetry and instrument panels, open drawers, close with Escape and return focus. Check narrow screens and saved choices. | `hudMinimize`, `hudCompactReadout`…`hudCompactHint`, `hudReadouts`…`readout`, `collapsePanel`, `hudInstruments`…`vehicleControls`, `hudCustomize`, `hudPanels` | Gap, flat controls | Open |
| 08 | Pin and remove shortcuts, reload and restore the defaults. | `hudShortcuts`, `hudShortcutSettings`…`hudReset` | Open | Open |
| 09 | Show the mini compass, apparent wind, heading, waypoint bearing and full dial. Change course and check the readings. | `hudMiniCompass`, `dial`, `hudWidgets`…`compassDetails` | Open | Open |
| 10 | Select the keyboard layout, inspect per-vehicle help and live stick input. Open a dialog while holding a key and verify release. | `showSticks`, `keyboardHelp`…`closeKeyboardHelp`, `sticks` | Open | Open |
| 11 | Switch controlled vehicle and cameras, orbit, recenter and cross the waterline. Verify FPV, onboard and downward views. | `view`, `controlTarget`…`onboardOption`, `recenterView` | Open | Open |
| 12 | Zoom from a local camera to the globe, move around it, toggle clouds, choose a world marker and fly back. | `planetView`, `showPlanetClouds` | Open | Open |
| 13 | Open the mast feed, select the side, capture a frame, export it and close. | `mastPanel`…`mastExport`, `mastCapture` | Open | Open |

## Harbor chart

| Test | Reproduce and compare | Original controls | Web | Native |
| --- | --- | --- | --- | --- |
| 14 | Open the chart, compare imagery, own position, marks, tracks, roster and legend. Pan, pinch, zoom and fit. | `harborMapButton`, `harborMap`…`harborMapCanvas`, `mapZoomOut`…`mapFit`, `harborMapLegend`…`harborMapRoster` | Open | Open |
| 15 | Choose a map spawn, change depth where allowed and verify the respawn position or rejection message. | `mapChooseSpawn`, `spawnForm`…`spawnStatus` | Open | Open |
| 16 | Import a georeferenced image, set all four bounds, adjust opacity, remove it and handle a bad file. | `mapOverlayButton`…`mapOverlayStatus` | Open | Open |

## Sailing

| Test | Reproduce and compare | Original controls | Web | Native |
| --- | --- | --- | --- | --- |
| 17 | Switch between hand steering, VMG and a loaded policy. Set the goal, ease the traveler and resume manual control. | `hobieControllerLabel`…`hobieController`, `helm`…`easeTraveler`, `policyCourseField`…`policyCourse` | Partial, manual and auto | Open |
| 18 | Haul and ease with keys, pointer and touch. Check sheet travel, tension and boom angle. Release the rudder to neutral. | `hobieTrimButton`, `hobieCockpit`…`mainsheetSlider`, `hobieRudderPanel`…`hobieQuickTrim`, `mainSheetStatus` | Partial, W/S change payout | Open |
| 19 | Set vang or downhaul, outhaul and halyard. Compare line loads and clew motion. | `vangControl`…`clewTravel`, `jibHalyardValue`…`jibHalyardLoad` | Partial, [Hobie replay](#hobie-replay) | Partial, [Hobie replay](#hobie-replay) |
| 20 | Adjust both travelers and the jib sheet separately, switch auto travelers and auto jib independently and test tack assist. | `hobieTrim`…`jibSheetLoad`, `cockpitJibSheet`…`cockpitJibCar` | Gap, coupled automation | Open |
| 21 | Move the crew in both axes, observe the weight marker and heel, then restore automatic trim. | `trampoline`…`weightPos`, `cockpitBallX`…`cockpitBallY` | Open | Open |
| 22 | Switch panel, steady lattice and unsteady lattice aerodynamics. Check the active solver and the resulting loads. | `sailAeroLabel`…`sailAeroStatus` | Partial, selector, 7 and applied model | Partial, control, 7 and applied model |

## Race committee

| Test | Reproduce and compare | Original controls | Web | Native |
| --- | --- | --- | --- | --- |
| 23 | Follow a timed start, fleet countdown, assists, start sequence, penalties, finish and winner. Check the compact clock. | `hudRaceClock`, `hudRaceStatus`, `raceSidebar`…`raceSequenceTitle` | Partial, race clock | Open |
| 24 | Check leg order, mark rounding, live positions, foul details, clearing turns and disqualification where applicable. | `raceLegs`…`raceFoulsTitle`, `racePenalty` | Open | Open |
| 25 | Load an example course, edit mark positions and JSON, read instructions, reject bad input and apply a valid course. | `openRaceCourse`, `raceCourseDialog`…`applyRaceCourse` | Open | Open |
| 26 | Switch leaderboard events, check best laps and clear a room leaderboard with the correct authority. | `bestLaps`…`clearRoomLeaderboard` | Open | Open |

## Players, NPCs and rooms

| Test | Reproduce and compare | Original controls | Web | Native |
| --- | --- | --- | --- | --- |
| 27 | Expand Players and NPCs, inspect status, toggle names, select a camera target and take control of an eligible NPC. | `fleetNameplates`, `showPlayerNames`, `fleetRoster`…`fleetEntries`, `hudPlayers`…`hudPlayersCount`, `takeNpcControl`…`takeNpcStatus` | Gap, roster | Gap, roster |
| 28 | Spawn a choice of wildlife, divers, boats, robots and opponents. Check role-specific options, errors and removal. | `crew`…`spawnResult` | Partial, two competitors | Open |
| 29 | Load a repository or local folder, select a model, add and remove an instance and report failures. | `repositoryModels`…`repositoryStatus` | Open | Open |
| 30 | Inspect the active room, invite by link and QR, switch connectivity and read diagnostics. | `fleetPane`…`fleetConnectionDetails`, `fleetButton`, `roomQrDialog`…`roomQrName` | Open | Open |
| 31 | Open chat, send and receive messages, share an invitation, close and reopen the log. | `roomChat`…`chatRoomQr`, `openChat` | Open | Open |
| 32 | Transfer room ownership, restart a race and enforce the room rules for sails, helm and crew. | `roomHostControls`…`roomAutoCrew` | Open | Open |
| 33 | Edit multiplayer settings, validate JSON, save, export and reset the network configuration. | `fleetNetworkDialog`…`fleetNetworkStatus` | Open | Open |

## Powerboats

| Test | Reproduce and compare | Original controls | Web | Native |
| --- | --- | --- | --- | --- |
| 34 | Set thrust, select drive and pivot modes, adjust port and starboard trim independently and restore auto tabs. Read fuel and motion. | `whalerKeys`, `motorPanel`…`shaftLeverScale`, `cruiserDrives`…`driveReadout`, `fuelReadout`…`motorKeys` | Open | Open |
| 35 | Set and release the anchor, run the bilge and check holding, ingress and hull integrity. | `cruiserIntegrity`, `anchorSwitch`, `anchorReadout`…`bilgeReadout` | Open | Open |
| 36 | Operate the stern lift and verify its position, attached load and status. | `moveSternLift`…`sternLiftStatus` | Open | Open |
| 37 | Go below, operate lights, aim and recenter the searchlight, switch the keel lamp and run the wipers. | `cabinControls`…`cabinLight`, `goBelow`, `searchLamp`…`keelLamp`, `lampCenter`, `wiperControl`…`lampTiltScale` | Open | Open |
| 38 | Change imaging sonar range, compare an echo with a target, check the chart, speed limit and fit action. | `motorSensors`…`cruiserChartCanvas` | Gap, display | Gap, display |
| 39 | Check both underwater camera views and toggle their lamp. | `cruiserCameras`…`openCamera` | Open | Open |

## Subsea and wildlife

| Test | Reproduce and compare | Original controls | Web | Native |
| --- | --- | --- | --- | --- |
| 40 | Check the submarine reticle, battery, imaging sonar fan, mapped returns, DVL legend and optical feed. | `subAim`…`subBattery`, `subPanel`…`sensorCam` | Gap, display | Gap, display |
| 41 | Switch submarine control and ballast modes. Adjust tank fill, compare target and actual fill, switch the lamp. | `subModeLabel`…`subLamp` | Open | Open |
| 42 | Change dive mode and depth, turn on the torch and check the mask and lens. | `diverMaskRim`…`diverLensOpening`, `diverModeLabel`…`diverMode`, `diverTorch` | Open | Open |
| 43 | Switch the shark controller, swim, feed and breach. Compare sonar, catch count and feeding state. | `feedingHeat`, `animalSensors`…`animalSonar`, `sharkControllerLabel`…`sharkController`, `animalPilot`…`swimKeys` | Open | Open |
| 44 | Fly and glide the gull, steer it and sound the call. | `gullCall` | Open | Open |

## Robotics

| Test | Reproduce and compare | Original controls | Web | Native |
| --- | --- | --- | --- | --- |
| 45 | Arm the aircraft, change flight mode and controller, fly a mission, auto-land, switch lights and cut the motors. | `flightModeLabel`…`flightModeStatus`, `flightHud` | Open | Open |
| 46 | Inspect the FPV feed, laser range, raw and processed flow and landing pad images and values. | `fpvVideo`, `droneSensors`…`dronePadReading` | Open | Open |
| 47 | Open the ground station in the panel and a separate tab, check both camera feeds and return control. | `openGroundStation`, `groundStation`…`groundLanding` | Open | Open |
| 48 | Call the drone taxi, grab the rope, change actuator mode and song. Check hearing and depth ranges. | `duckTaxiCall`…`duckActuator`, `duckSensors`…`duckRanges` | Open | Open |

## Physics inspection

| Test | Reproduce and compare | Original controls | Web | Native |
| --- | --- | --- | --- | --- |
| 49 | Enter physics view. Inspect a part, bodies, joints, force and moment vectors. Toggle selected labels and all labels. | `physicsCanvas`, `showForces`, `physicsView`, `physicsLayers`…`physicsAllLabels`, `physicsStatus` | Partial, rig and loads | Partial, rig and loads |
| 50 | Show collision and inertia shapes independently, compare them with the solved pose and hide them. | `collisionShapes`…`inertiaShapes` | Gap | Open |
| 51 | Show camera cones, DVL rays and drone covariance in their applicable views. | `cameraCones`, `subDvlLabel`…`showDroneCovariance`, `droneCovariance` | Gap | Open |
| 52 | Select each diver load group and verify the legend and vectors. | `diverLoadChoice`…`diverLoadKey` | Gap | Open |
| 53 | Show hull sections and the sampled wave grid. Compare automatic, height, pontoon samples, local wake, wind sea, shared wake, contours and combined fields at the same coordinates. | `physicsHulls`…`physicsWater`, `waveLayerControl`…`waveLayer` | Partial, [local wake, incident fields and pontoons](#hobie-replay) | Partial, [local wake, incident fields and pontoons](#hobie-replay) |
| 54 | Show apparent airflow, water current and streamlines. Check the flow status and open the wreck flow view. | `physicsAir`…`streamlineStatus`, `wreckFlowLink` | Gap | Open |

## Environment, graphics and performance

| Test | Reproduce and compare | Original controls | Web | Native |
| --- | --- | --- | --- | --- |
| 55 | Change wind, sea state, sky and storm. Check both the report and the simulated surface. | `setup`…`environmentSettings`, `windOut`…`storm` | Open | Open |
| 56 | Switch scene renderer, method and GUI backend, enable CRT and change quality. Check visible water, vehicle, sky and effects. | `crtOverlay`, `crtFilter`, `rendererControl`…`quality`, `qualityDescription`…`qualityEffects` | Gap, ray water | Open |
| 57 | Change simulation speed, measure frame headroom and save responsiveness. Compare displayed timing with the worker clock. | `runStats`, `simulationSpeed`, `measureFrames`…`frameResult` | Open | Open |
| 58 | Capture the live, worst 2 s and worst 10 s timelines. Inspect phases, budgets and overruns, pan, freeze, resume and clear without pausing the simulation. | `performanceInstrument` | Open | Open |

## Sound

| Test | Reproduce and compare | Original controls | Web | Native |
| --- | --- | --- | --- | --- |
| 59 | Mute audio, change effects volume, tune the radio and try the cabin source, a local recording and reset. Check output at the listener. | `hudMusic`, `cabinRadio`…`cabinRadioStatus`, `musicRadioOpen`…`resetRadioRecording`, `sound`, `theme` | Open | Open |

## Training

| Test | Reproduce and compare | Original controls | Web | Native |
| --- | --- | --- | --- | --- |
| 60 | Enter training, focus a model or fleet, zoom, step, play and close the viewport. | `modelTraining`…`trainingPlayback`, `entryModelTraining` | Open | Open |
| 61 | Change overlays and waves. Configure task, controller, initialization, physics, backend, workers, lanes, count and objective. | `modelTrainingOverlayLabel`…`modelTrainingAvailability` | Open | Open |
| 62 | Refresh local and saved runs, import and export a policy, apply it and restore the prior one. | `modelTrainingLocalLinks`…`modelTrainingApplied` | Open | Open |
| 63 | Start a run and verify progress, metrics, path plots, reward and error history. | `modelTrainingStatus`…`modelTrainingError` | Open | Open |

## Actions outside the static page

| Test | Reproduce and compare | Original controls | Web | Native |
| --- | --- | --- | --- | --- |
| 64 | Switch between live, pinned and custom forecasts. Apply and clear timed overrides. Check the same instant in UTC, world and browser local time. | `weather-settings.mjs` | Open | Open |
| 65 | Pick a recording, play, pause, skip, shuffle and restore volume across visits. Check the title and playback position. | `music-radio.mjs` | Open | Open |
| 66 | Spawn a person, choose the motion and inspect the resulting actor in the scene. | `actor-spawn-panel.mjs` | Open | Open |
| 67 | Change individual visible instruments, close or collapse a pinned panel and restore a separate compact layout. | `harbor-hud.mjs` | Open | Open |
| 68 | Exercise model camera presets, keyboard cycling, pointer and touch look, wheel zoom and focus loss. | `camera-system.mjs` | Open | Open |
| 69 | Inspect both sailing rigs at rest and under load. Verify slack falls, block travel, clew positions, mast bend, rudder links, fabric deformation and stable deck visibility. | `board/boat.mjs` | Partial, moving blocks, sheet falls and sail meshes | Partial, moving rig and sail meshes |
| 70 | Watch all telltales from both sides through luffing and a tack. Verify anchors stay on the cloth. | `board/sail-telltale.mjs` | Partial, five pairs attached, tack check open | Partial, anchor and tack checks open |
| 71 | Inspect individual rig parts, travelers, rudders and hull samples. Check arrow directions, units and occlusion. | `physics-view.mjs` | Partial, part list and sampled arrows | Partial, grouped part list and sampled arrows |
| 72 | Run a paired scenario with a peer, change the controlled vessel and check attached bodies, shared wakes, sounds and time after a reset. | `ocean-entry.mjs` | Open | Open |

## Selector behavior

Each row covers a single original selector and its authored option values in order. A dash means all choices arrive at runtime. ∅ is an empty value. Check every available choice, the initial selection and the effect of leaving and returning.

| Test | Reproduce and compare | Original controls | Web | Native |
| --- | --- | --- | --- | --- |
| 73 | Change flight mode on the same airframe and compare stick response. Check unavailable policies and automatic landing. | `select flightMode` · `0 1 2 acro-policy takeoff 3 auto race` | Open | Open |
| 74 | Check the active controller against the session backend and available controller list. | `select flightController` · `modelica` | Open | Open |
| 75 | Hold the camera fixed and confirm sonar scale, range rings and echo distance after each change. | `select cruiserSonarRange` · `100 200 350` | Open | Open |
| 76 | Select each underwater feed alone, then return to all five. Preserve selected state across collapse. | `select echoCamera` · `all motorBow motorStern motorPort motorStarboard motorKeel` | Open | Open |
| 77 | Choose two events, verify standings and links change, and handle an empty directory. | `select Leaderboard event` · `–` | Open | Open |
| 78 | Switch the mast feed through all directions and check a captured frame against its selected direction. | `select mastPort` · `0 1 2 3` | Open | Open |
| 79 | Take control, switch to a view-only peer, then remove it. Verify command ownership and the restored camera. | `select controlTarget` · `–` | Open | Open |
| 80 | Cycle the applicable viewpoints for each entity. Check orientation, underwater effects, clip planes and returning to orbit. | `select cameraDepth` · `deck line keel fpv droneDown onboard gull whale shark manta diver diverEyes` | Open | Open |
| 81 | Hand steer, give the helm to the course controller, load a learned policy and recover manual steering. | `select hobieController` · `manual vmg rl` | Open | Open |
| 82 | Switch the robot audio and verify stopping and switching vehicles release the prior audio source. | `select duckSong` · `off chorale music` | Open | Open |
| 83 | Select each actuator mode, move a joint and compare measured response and displayed limits. | `select duckActuator` · `position electrical` | Open | Open |
| 84 | Compare panel, steady lattice and unsteady lattice loads with matching trim and weather. Show the active model. | `select sailAero` · `0 1 2` | Partial, [Hobie replay](#hobie-replay) | Partial, applied model only |
| 85 | Switch between hand control, a loaded swimmer policy and autonomous motion. Verify input ownership. | `select diverMode` · `manual learned auto` | Open | Open |
| 86 | Run the same encounter under each policy and verify controller state and load failures. | `select sharkController` · `deterministic pretrained` | Open | Open |
| 87 | Change submersible position hold, auto level and acro modes. Observe the attitude and control targets. | `select subMode` · `0 1 2` | Open | Open |
| 88 | Check target depth, tank level and lift response, including surfacing. | `select subBallastMode` · `auto manual float` | Open | Open |
| 89 | Try port and starboard courses, close hauled and running. Hold the achieved course and check wraparound. | `select policyCourse` · `hold 45 90 135 175 -45 -90 -135 -175` | Open | Open |
| 90 | Observe both drives in linked, pivot and joystick twist modes. Check return to neutral. | `select driveMode` · `0 1 2` | Open | Open |
| 91 | Compare wave elevations, roll and the sea state readout, including flat water. | `select seaState` · `0 .45 1.1 1.5` | Open | Open |
| 92 | Verify sky, sun, lighting and clock behavior in each setting. Reset to the session clock. | `select sky` · `Day Sunset Moonlit Night Cycle Clock` | Open | Open |
| 93 | Select each load source. Verify the selected sites, arrow direction, units and matching legend with no stale loads. | `select diverLoadGroup` · `overview buoyancy weight drag joints strokes contact all` | Open | Open |
| 94 | Pick one live body, inspect its connected joints, switch bodies, and return to overview. Test part removal. | `select inspectPart` · `∅` | Open | Open |
| 95 | Switch the water source at a fixed instant. Check positions, units, elevation sign and idle states. See the layer checks below. | `select waveLayer` · `auto surface pontoons near wind wake contours all` | Partial, [local wake, incident fields and pontoons](#hobie-replay) | Partial, [local wake, incident fields and pontoons](#hobie-replay) |
| 96 | Swap hosts without losing pose or user settings. Display capability errors if selection fails. | `select sceneRenderer` · `three modelica` | Open | Open |
| 97 | Compare the boat, water, HUD and lights in both methods with identical camera settings. | `select sceneRenderingMethod` · `raster ray` | Open | Open |
| 98 | Exercise the same shortcut, menu and close action on both UI backends and check fallback. | `select guiManager` · `html bevy` | Open | Open |
| 99 | Check actual resolution, readability of equipment, effects and frame time at each preset. | `select quality` · `low balanced high` | Open | Open |
| 100 | Check requested versus achieved time rate over a fixed wall interval. Include pause and resume. | `select simulationSpeed` · `1 1.5 2 4 8 10 16 20` | Open | Open |
| 101 | Select available room hosts. Check identity and automatic recovery after a disconnect. | `select hostTarget` · `∅` | Open | Open |
| 102 | Filter NPC types by supported capabilities. Spawn and remove one of each available type. | `select spawnKind` · `–` | Open | Open |
| 103 | Change the NPC type and check controller choices, assignment and readback in Players. | `select npcController` · `–` | Open | Open |
| 104 | Move a diver between dive sites. Compare the chart, depth and initial pose. | `select npcDiveSite` · `–` | Open | Open |
| 105 | Spawn a walking robot and one on rollers. Check contact and movement after switching focus. | `select npcMicroduckMode` · `walk rollers` | Open | Open |
| 106 | Load a folder, choose a model and recover from invalid files and unsupported models. | `select repositoryModel` · `–` | Open | Open |
| 107 | Select an instance of a repository model and confirm removal targets the right instance. | `select repositoryInstances` · `–` | Open | Open |
| 108 | Compare movement and help text under each keyboard layout. Verify blur releases all inputs. | `select keyLayout` · `wasd mode2` | Open | Open |
| 109 | Select each sensor model and inspect the delivered image, field of view, tracking and invalid readings. | `select flowSensor` · `PAW3902 PMW3901` | Open | Open |
| 110 | Turn at nonzero speed and compare mast-relative and true wind directions and units. | `select compassWind` · `apparent true` | Open | Open |
| 111 | Switch between fleet and individual lane focus. Verify camera target, charts and selected lane. | `select modelTrainingFocus` · `-1` | Open | Open |
| 112 | Switch from live training to replay and back. Confirm position in the timeline and displayed controls. | `select trainingPlayback` · `live replay` | Open | Open |
| 113 | Change the task and verify only applicable vehicle, policy and objective controls remain. | `select modelTrainingTask` · `–` | Open | Open |
| 114 | Check stabilization and acro tasks in the training preview, run settings and playback. | `select modelTrainingFlight` · `drone drone-acro` | Open | Open |
| 115 | Select each source of weights. Check unavailable and incompatible policy feedback. | `select modelTrainingInit` · `scratch pretrained current` | Open | Open |
| 116 | Verify execution device and unavailable-device handling for simulation. | `select modelTrainingPhysics` · `cpu cuda` | Open | Open |
| 117 | Verify execution device and unavailable-device handling for learning. | `select modelTrainingBackend` · `cpu gpu` | Open | Open |
| 118 | Check automatic and manual batch dimensions, minimum and maximum bounds and lane selector. | `select modelTrainingLanes` · `auto 1 4 16 32 64 manual` | Open | Open |
| 119 | Check the empty placeholder, load two runs, refresh, restore one and compare policy metadata. | `select modelTrainingSaved` · `No saved policies` | Open | Open |
| 120 | Check mark sequence and gates for all examples. Edit a mark and confirm the custom state. | `select raceCourseExample` · `triangle windwardLeeward olympic outerTrapezoid ∅` | Open | Open |
| 121 | Change the controllable entity and update supported worlds, preview and spawn points. | `select vehicleType` · `–` | Open | Open |
| 122 | Compare world-specific options and verify the model, map, environment and launch scene agree. | `select worldType` · `ocean basin tunnel` | Open | Open |
| 123 | Change room ordering and inspect ties and empty lists without dropping the selected room. | `select fleetSort` · `players name public private` | Open | Open |
| 124 | Change advertised room visibility, invitation and password affordances. | `select fleetAccess` · `public private` | Open | Open |
| 125 | Select each launch location, check map highlight and spawn at the same coordinates. | `select entrySpawn` · `–` | Open | Open |
| 126 | Choose each map option. Preserve the selected launch point and check cancel. | `select entryMapChoice` · `–` | Open | Open |
| 127 | Choose a compatible replacement and confirm the preview, active controls and pose update together. | `select respawnVehicle` · `–` | Open | Open |
| 128 | Select each compatible point, respawn, and check position, heading and focus. | `select spawnPoint` · `–` | Open | Open |

## Controls without IDs

The same caption can appear on different dialogs. These controls follow document order. The unnamed event selector is included above.

| Test | Reproduce and compare | Original controls | Web | Native |
| --- | --- | --- | --- | --- |
| 129 | Send a chat message with the form and check echo, empty input and focus. | `button Send` | Open | Open |
| 130 | Switch the echo panel from chart to sonar and check the active button and feed. | `button Sonar` | Open | Open |
| 131 | Switch from sonar to chart without losing the sonar scale or position. | `button Chart` | Open | Open |
| 132 | Check forward underwater feed in single and tiled mode. | `canvas motorBow` | Open | Open |
| 133 | Check aft underwater feed in single and tiled mode. | `canvas motorStern` | Open | Open |
| 134 | Check port underwater feed in single and tiled mode. | `canvas motorPort` | Open | Open |
| 135 | Check starboard underwater feed in single and tiled mode. | `canvas motorStarboard` | Open | Open |
| 136 | Check the downward camera at the keel against the depth reading. | `canvas motorKeel` | Open | Open |
| 137 | Toggle reflections and check the rendered water independently of the overall quality preset. | `input reflections` | Open | Open |
| 138 | Toggle refraction and compare submerged geometry at a grazing angle. | `input refraction` | Open | Open |
| 139 | Toggle shadows and check the hull, sail and world casting. | `input shadows` | Open | Open |
| 140 | Toggle spray and check an active bow wave. | `input spray` | Open | Open |
| 141 | Toggle breakers and inspect a breaking wave at the shoreline. | `input breakers` | Open | Open |
| 142 | Toggle shafts, submerge and observe light rays. | `input shafts` | Open | Open |
| 143 | Open the in-session network dialog and return to the same menu. | `button Network settings` | Open | Open |
| 144 | Open the in-session information sheet and return to the same menu. | `button About` | Open | Open |
| 145 | Check the displayed setting while easing and hauling the jib. | `output cockpitJibSheet` | Open | Open |
| 146 | Move the main traveler and compare the indicated position. | `output cockpitMainCar` | Open | Open |
| 147 | Move both jib travelers and compare the indicated position. | `output cockpitJibCar` | Open | Open |
| 148 | Move the crew fore and aft and verify the indicated direction and limit. | `output cockpitBallX` | Open | Open |
| 149 | Move the crew across both hulls and verify port and starboard signs. | `output cockpitBallY` | Open | Open |
| 150 | Switch tack assistance on and off and tack under sail. | `input autoJib` | Open | Open |
| 151 | Toggle automatic deck control. Verify the manual settings are applied when enabled. | `input autoDeck` | Open | Open |
| 152 | Toggle automatic trim. Check sheet length, command ownership and restoration. | `input autoTrim` | Open | Open |
| 153 | Close the ground station, release input capture and restore the prior camera. | `button Close` | Open | Open |
| 154 | Open the ground station setup instructions. | `a Setup instructions` | Open | Open |
| 155 | Close an invitation QR code and check focus returns to its trigger. | `button Close` | Open | Open |
| 156 | Close the race course dialog and verify the applied course persists. | `button Close` | Open | Open |
| 157 | Cancel network editing and check the old connection settings. | `button Cancel` | Open | Open |
| 158 | Choose invitation entry and validate a malformed invitation. | `input invite` | Open | Open |
| 159 | Join an available room and check behavior when there are none. | `input any` | Open | Open |
| 160 | Host a room and check the resulting name and visibility. | `input host` | Open | Open |
| 161 | Open and return from network settings before launching. | `button Network settings` | Open | Open |
| 162 | Open and return from the information sheet before launching. | `button About` | Open | Open |
| 163 | Close the information sheet without launching. | `button Close` | Open | Open |
| 164 | Check the facility link from the information sheet. | `a PURT` | Open | Open |
| 165 | Check the wave basin link from the information sheet. | `a IIHR Wave Basin` | Open | Open |
| 166 | Open the wind tunnel comparison. | `a Wind tunnel comparison` | Open | Open |
| 167 | Check the character source attribution. | `a Character pack` | Open | Open |
| 168 | Check the audio credits destination. | `a Track credits and licenses` | Open | Open |
| 169 | Close the harbor map and preserve the active vehicle. | `button Close` | Open | Open |
| 170 | Apply the imported chart overlay and check alignment. | `button Show overlay` | Open | Open |
| 171 | Confirm a chart location, then check pose and camera reset. | `button Respawn here` | Open | Open |

## Generated inspection content

Exercise these separately from checking that the menu opens. Use a moving camera, change the input and confirm the displayed measurement follows the selected part.

| Test | Reproduce and compare | Original controls | Web | Native |
| --- | --- | --- | --- | --- |
| 172 | Check each triangle of the main and jib grids against the cloth during a tack. Inspect flexed luffs and the clipped jib clew. | `physics-view.mjs` | Partial, 42 quadrilaterals and clipped clew | Partial, 42 quadrilaterals and clipped clew |
| 173 | Display each batten separately from the surface. Compare flex, endpoints and orientation through a gust. | `physics-view.mjs` | Partial, panel rows | Partial, panel rows |
| 174 | Follow mast nodes, both shrouds, forestay, jib luff and bridle, including adjustment cord and springs. | `physics-view.mjs` | Partial, mast and stays | Partial, mast and stays |
| 175 | Check traveler cars, stops, upper and lower sheaves, jib blocks and visible entry points against the solved sheet paths. | `physics-view.mjs` | Partial, sheet paths and moving blocks | Partial, sheet paths and moving blocks |
| 176 | Check boom elevation and gooseneck against the rendered hinge, mainsail foot and bail through a full haul. | `physics-view.mjs` | Partial, moving gooseneck | Partial, moving gooseneck |
| 177 | Toggle rudder sections. Check all nine cross sections on each moving blade and both leading and trailing edges. | `physics-view.mjs` | Partial, nine stations on each moving blade | Partial, nine stations on each moving blade |
| 178 | Show hull sections. Count six hydrostatic strips per hull and compare against the wet lengths under heel. | `physics-view.mjs` | Partial, station outlines | Partial, station outlines |
| 179 | Toggle physics without changing simulation state. Inspect a part by pointer, touch or part list, clear selection and hide labels independently. | `physics-view.mjs` | Partial, [part selection and clearing](#hobie-replay) | Partial, grouped selection of Main panel 9 |
| 180 | Check the force legend, arrowheads, displayed newtons, source, application point and line of action. | `physics-view.mjs` | Partial, nine arrows and newton labels | Partial, nine arrows and newton labels |
| 181 | Check torque arcs, direction, origin, units and moment source on each rig. | `physics-view.mjs` | Partial, two torque arcs with moment readings | Partial, two torque arcs with moment readings |
| 182 | Automatic water mode must choose pontoon samples, swimmer wake or general surface according to available fields. | `physics-view.mjs` | Partial, [Hobie auto and mode changes](#hobie-replay) | Partial, pontoon traces |
| 183 | Surface height must follow actual elevation, including swell, and move in world coordinates. | `physics-view.mjs` | Partial, [625 samples](#hobie-replay) | Partial, 625 samples |
| 184 | Compare the two pontoon traces with the exact section elevations used in hydrostatics, including motion at a fixed world point. | `physics-view.mjs` | Partial, [24 solved stations](#hobie-replay) | Partial, 24 solved stations |
| 185 | Local displacement wake must show measured disturbances, source positions and quiet state. | `physics-view.mjs` | Partial, [signed source intervals](#hobie-replay), quiet hull in tests | Partial, [source intervals and heights](#hobie-replay), quiet hull in tests |
| 186 | Wind sea must isolate incident wind waves from swell and displacement wakes. | `physics-view.mjs` | Partial, separate field | Partial, separate field |
| 187 | Shared displacement wake must show a passing vessel, continue after removal and report when no data are available. | `physics-view.mjs` | Gap | Gap |
| 188 | Show signed wake contours with a zero crossing, crest and trough. Check the scale and source at the picked point. | `physics-view.mjs` | Partial, [signed displacement and range](#hobie-replay), no point probe | Partial, [signed displacement and range](#hobie-replay), no point probe |
| 189 | Combine active wave fields with distinct colors and a source legend, including swimmer displacement when relevant. | `physics-view.mjs` | Partial, [key, local wake, incident sea and stations](#hobie-replay) | Partial, key, local wake and incident fields |
| 190 | Sample current direction, magnitude, wet depth, origin and status in still water and near the wreck. | `physics-view.mjs` | Partial, hull drift and combined velocity | Partial, hull drift and combined velocity |
| 191 | Show streamlines separately from arrows, verify flow status and follow the wreck flow link. | `physics-view.mjs` | Gap | Gap |
| 192 | Compare apparent wind vectors through a sail wake and rotor flow. Check that arrows update as the body turns. | `physics-view.mjs` | Partial, apparent wind on main and jib | Partial, apparent wind on main and jib |
| 193 | Inspect body contact shapes, self-contact capsules, contact points and maximum compression for a walking robot. | `physics-view.mjs` | Gap | Gap |
| 194 | Check camera frusta, sensor axes, valid and rejected DVL beams and covariance ellipsoids on the relevant bodies. | `physics-view.mjs` | Gap | Gap |

## Expandable sections

For each original summary, open, collapse, reopen and restore focus by keyboard and touch. Verify disclosure state, dynamic text and space returned to the viewport. Compare the equivalent task in each host, even when its grouping changed.

| Test | Reproduce and compare | Original controls | Web | Native |
| --- | --- | --- | --- | --- |
| 195 | Check instrument feeds and live counts. | `summary Room chat`, `summary Argos 350 · 3D imaging sonar`, `summary Underwater cameras`, `summary Fish finder · 0 fish caught`, `summary Imaging sonar`, `summary Optical camera`, `summary Race committeeRace—` | Open | Open |
| 196 | Check helm, race progress and deck settings. | `summary Race in detail`, `summary Players & NPCs`, `summary Sail trim`, `summary Travelers & jib sheet`, `summary Crew & ballast`, `summary Throttle, lights & deck equipment` | Open | Open |
| 197 | Check environment, rendering, performance and sound settings. | `summary Environment`, `summary Sea state · sampling waves`, `summary View & diagnostics`, `summary Graphics & performance`, `summary Audio` | Open | Open |
| 198 | Check room, roster and model choices. | `summary Multiplayer fleet`, `summary Connection details`, `summary Players`, `summary Spawn NPC`, `summary Repository models` | Open | Open |
| 199 | Check sensors, keyboard help and shortcuts. | `summary Keyboard shortcuts`, `summary MicroDuck sensors`, `summary Downward-facing cameras`, `summary Toolbar shortcuts` | Open | Open |
| 200 | Check onboard controls, briefing and additional options. | `summary Crew & trim`, `summary Cameras`, `summary Sailing instructions`, `summary More options` | Open | Open |

## Controls created at run time

These checks cover the original Ocean entry point and its local imports. Include controls created for a particular model, during a mode change or after joining a room. Compare the resulting action, output and recovery path, even if the host uses a different widget. For web-specific tasks such as a failed WebGPU launch, exercise the corresponding desktop failure and record how recovery differs.

The test follows relative module imports and looks for control construction and input or gesture handlers. This catches new modules using those patterns. It cannot infer every state of a generated form, delegated listener or canvas. Recheck the interactions when a module changes.

| Test | Reproduce and compare | Original controls | Web | Native |
| --- | --- | --- | --- | --- |
| 201 | Activate each available motion, check the changing status, prevent duplicate requests during a spawn and recover from a failed request. | `actor-spawn-panel.mjs` | Open | Open |
| 202 | Change the browser HUD backend during a session. Confirm focus and live updates survive the swap. | `browser-bevy-hud.mjs` | Open | Open |
| 203 | Switch renderers during startup and while sailing. Check pending, ready, device loss, fallback and retry with the same scene. | `browser-viewport.mjs` | Open | Open |
| 204 | Toggle the CRT filter in a live frame. Verify the image and persisted state after reopening. | `crt-filter.mjs` | Open | Open |
| 205 | Move the cruiser away from the center and fit the chart again. Check bounds as the vessel moves. | `cruiser-chart.mjs` | Open | Open |
| 206 | Change range and tab, select a return by pointer and check the active view and range on returning to the tab. | `cruiser-sonar.mjs` | Open | Open |
| 207 | Zoom while training the diver and check the scroll limits. Moving outside the viewport should restore normal scrolling. | `diver-training-view.mjs` | Open | Open |
| 208 | Expand the connection trace, copy it, check feedback and collapse it. Repeat with clipboard permission denied. | `fleet-debug.mjs` | Open | Open |
| 209 | Change world and entry type twice. Verify compatible vehicles, spawn points and availability after each repopulation. | `fleet-menu.mjs` | Open | Open |
| 210 | Change the mapped location, pan, zoom, fit and cancel. Reopen, accept, then verify the chosen launch and pose. | `fleet-menu.mjs` | Open | Open |
| 211 | Switch between solo and network launch, join a locked room with corrected credentials, and check directory refresh and validation on submission. | `fleet-menu.mjs` | Open | Open |
| 212 | Enter a duplicate or invalid display name, then correct it. Verify the validation message clears and the visible name updates. | `fleet-name.mjs` | Open | Open |
| 213 | Open connection settings. Check service links, validity, saved changes, reset and feedback in the room picker. | `fleet-network.mjs` | Open | Open |
| 214 | Load a model directory and verify model and instance choices. Spawn, remove and reload, including empty or invalid directories. | `fleet-repository-menu.mjs` | Open | Open |
| 215 | Cause a failed frame and retry from the error panel. Verify only one session, event handler and canvas set remain. | `frame-errors.mjs` | Open | Open |
| 216 | Open a form with model-supplied choices. Verify labels, option ordering, current selection and submitted value after reloading the model. | `gui-form.mjs` | Open | Open |
| 217 | Select instruments to show, dismiss and reopen them by keyboard and pointer. Check compact readout, minimization, focus return and reset. | `harbor-hud.mjs` | Open | Open |
| 218 | Use the crew, players and race-clock shortcuts, open nested drawers, back out and resize across the compact breakpoint. | `harbor-hud.mjs` | Open | Open |
| 219 | Tap to select, pan with pointer capture, zoom under the cursor and pinch around a moving midpoint. A drag or cancelled touch must leave selection alone. | `harbor-map-input.mjs` | Open | Open |
| 220 | Change the populated class or hull list while scores arrive. Check live status, class-specific reset and the disabled state when unavailable. | `lap-board.mjs` | Open | Open |
| 221 | Point to a force or moment arrow by mouse and touch. Compare the force or torque and its units with the same committed sample. | `load-vectors.mjs` | Open | Open |
| 222 | Add, remove and replace the selected map layer. Check the dismissed dialog and failed-load recovery. | `map-overlay.mjs` | Open | Open |
| 223 | Hold a motion key then focus a text field, switch tabs or leave the session. Verify all pressed actions release. | `microduck-play.mjs` | Open | Open |
| 224 | Choose all instances and single trajectories. Check labels, reset and removal when the instance count changes. | `model-training-paths.mjs` | Open | Open |
| 225 | Switch tasks and models, train with different lane counts and physics backends. Check the device limit, refresh and path overlays. | `model-training.mjs` | Open | Open |
| 226 | Load, save, apply and restore a controller. Try a bad file and a new model while a saved choice is selected. | `model-training.mjs` | Open | Open |
| 227 | Open from settings and the shortcut. Check focus, close, previous, next, shuffle, pause, mute, volume and the current recording credits. | `music-radio.mjs` | Open | Open |
| 228 | Toggle the performance displays and compare real-time factor, frame rate, category bars and peak choices. Freeze, clear and resume. | `performance-hud.mjs` | Open | Open |
| 229 | Move the timing panel with keys and pointer, check viewport bounds after resize, close it and reopen. | `performance-hud.mjs` | Open | Open |
| 230 | Move into planet view and back. Check status updates on delay or failure, including the return to local view. | `planet-viewport.mjs` | Open | Open |
| 231 | Enter a world through a projected marker by double-click and by keyboard. Check overlapping or off-screen markers. | `planet-world-markers.mjs` | Open | Open |
| 232 | Check populated model cameras, the active preset and switching back after the active view is removed. | `presentation-system.mjs` | Open | Open |
| 233 | Compare generated renderer names, selected method and saved URL after repeated changes. Test an unavailable backend. | `renderer-choice.mjs` | Open | Open |
| 234 | Use Overview and each grouped part in the selector. Click a joint shared by several parts repeatedly. Verify highlighting, live label and clearing selection. | `rig-selection.mjs` | Partial, [list and clearing](#hobie-replay), shared point unit test | Partial, grouped part list |
| 235 | Expand and collapse groups, check choice index and slider value, held-input release, live output and reset after replacing the session. | `session-controls.mjs` | Open | Open |
| 236 | Orbit a training subject by pointer and release beyond the viewport. Verify focus, cancellation and independent camera state. | `training-camera.mjs` | Open | Open |
| 237 | Zoom the training fleet and focus one instance. Check the view follows a moving subject across replay frames. | `training-fleet-view.mjs` | Open | Open |
| 238 | Change playback during training and after completion, then change sessions. Confirm the displayed replay time and selected subject. | `training-replay.mjs` | Open | Open |
| 239 | Switch source and timezone, set an epoch, use the clock, load local weather, apply a storm, clear it and check pinning and forecast links. | `weather-settings.mjs` | Open | Open |
| 240 | Choose among newly registered vehicles, change camera depth and verify the matching underwater cameras. Remove options from a previous vehicle. | `ocean-entry.mjs` | Open | Open |
| 241 | Open the walking robot view, check live walking status and export the telemetry file. Compare exported fields and units with the live display. | `ocean-entry.mjs` | Open | Open |
| 242 | Edit east and north coordinates for each race mark. Verify the preview, draft recovery and course update, including invalid coordinates. | `ocean-entry.mjs` | Open | Open |
| 243 | Change between free, orbit zoom, skipper, ducks, towel and island cameras. Verify options track available actors and locations. | `ocean-entry.mjs` | Open | Open |
| 244 | Choose deterministic or checkpoint controllers for sharks and sailing NPCs. Verify training round, dive site and changed spawn options. | `ocean-entry.mjs` | Open | Open |
| 245 | Join and leave while a host target is selected. Test take control, permission-specific moderation, offline rows and stale targets. | `ocean-entry.mjs` | Open | Open |
| 246 | Change the number of local gulls, spawned animals and remote ducks. Follow each actor and remove it, then check fallback and list cleanup. | `ocean-entry.mjs` | Open | Open |
| 247 | Use each paired trim stepper and hold through its limits. Verify the linked slider, sign and angle, including reversed rudder input. | `ocean-entry.mjs` | Open | Open |
| 248 | Use the swimming speed button and the touch stick together. Cancel one pointer, release the other and check motion stops. | `ocean-entry.mjs` | Open | Open |
| 249 | Choose the local position-hold drone or autopilot sub and the available controller firmware. Check the view, disabled options and change in control. | `ocean-entry.mjs` | Open | Open |
| 250 | Inspect each hoist target, phase and unavailable reason. Change or lose the chosen cruiser then verify reselection before transfer. | `ocean-entry.mjs` | Open | Open |
| 251 | Download the responsiveness report during activity. Check separate diagnostics, performance and fleet data against the visible timelines. | `ocean-entry.mjs` | Open | Open |
| 252 | Check camera choices for moving wildlife and the spectator after changing vehicle and leaving a fleet. Verify camera names stay unique. | `ocean-entry.mjs` | Open | Open |
| 253 | Force a startup failure in the alternate renderer. Open the Three.js recovery link and verify it preserves the rest of the launch choices. | `ocean-entry.mjs` | Open | Open |
| 254 | Open the shared radio from the cassette, collapse and expand it, change the volume and verify playback resumes at the same level after a priority call. | `session-radio.mjs` | Open | Open |

## Hobie replay

Launch the Hobie 16 at the Harbor launch in Open Ocean. The [browser replay](https://github.com/CogniPilot/rumoca/blob/main/packages/lab/check-ocean-inspection.mjs) checks the rendered overlay itself. Run it against a packaged site with Playwright and Chromium. Use a windowed WebGPU-capable browser for the two Modelica renderers. Set `PLACEMENT_SHOTS` to save the pressure and wave frames.

```sh
node packages/lab/check-ocean-inspection.mjs "$SIM_URL" three
SHOW_BROWSER=1 node packages/lab/check-ocean-inspection.mjs "$SIM_URL" raster
SHOW_BROWSER=1 node packages/lab/check-ocean-inspection.mjs "$SIM_URL" ray
```

In **Controls → Sail trim**, open the bank and immediately press **7**. The active model should change from Panel to Steady lattice. Select the unsteady model in the dropdown and return to Panel. Check the separate active model readout after each change. On native, use **7** or the adjacent on-screen button to cycle the three modes.

Haul and ease the mainsail outhaul and downhaul. The browser replay uses End and Home on each slider. Native uses T and R to haul, G and F to ease. Wait for the live readings to settle. The Hobie reached +6.3 cm and −11.7 cm clew offset, with downhaul loads of approximately 751 N and 0 N, in the solver and the native view. **Deck** shows the jib halyard load. Use O and L to change the setting. Compare the live load with an equivalent run at the same wind, motion and trim.

1. Open **Instruments → Physics → Inspect part**. Select **Main panel 9**. The overlay should open, the pressure layer should turn on and one label in pascals should move with the sail. Turn off **All part labels** if necessary.
2. Choose **Starboard water 9**. Verify the selected point is on the starboard trace and the wave layer changes to the pontoon samples. Turn off **Wave grid** and check that the selection clears.
3. Re-enable the wave grid. Check 625 samples for each incident field, 24 for the pontoon stations and 2,401 for **Local displacement wake**. Confirm **All fields** combines 3,675 points. Turning off **Sail panels & battens** should remove the 42 panel cells independently. Disable **Physics view** to clear the overlay.
4. Choose **Wake contours** while moving. The range above the plot is signed displacement in cm. Troughs are blue and crests orange. The first contour is half a centimetre from equilibrium, so a quiet patch can have no lines. **Local displacement wake** marks the active sections of both hulls and **All fields** includes a color key.
5. Repeat in the native app using the grouped list and page controls. Compare the labels, live units, direction of arrows and water traces at the same simulation time.

On the Harbor launch replay Three.js, Modelica raster and Modelica ray showed 42 sail cells, switched to the 24 immersion stations and drew the local wake in gold with the two incident fields. Native Bevy showed the same gold grid in the local view. The Rust tests exercise a quiet hull, reversed speed, rotation of a single active section and changes of the displacement inputs between incident grid samples. In a moving-boat replay 11 of 14 source intervals contributed to the local view. The Three.js contour frame had 74 segments and spanned −1.59 to +1.20 cm. The native view showed −1.24 to +0.78 cm at a different instant. This solo placement does not supply a peer wake grid.

The counts test the source and the switches. The replay checks overlay pixels and the sky and sea in the composited frame. Neither verifies the exact position of every attachment or the direction of every force. Use the additional rows above to record those checks.
