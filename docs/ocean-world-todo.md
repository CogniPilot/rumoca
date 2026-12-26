# Ocean World requests

## Verified in the interactive preview

- Start Ocean World with a pinned NOAA GFS forecast for 42° N, 67° W at 15:00 UTC on December 24, 2026. Retain live weather, custom pinned files, and timed weather overrides.
- Set the clock in UTC, the world's local time, or the browser's local time.
- Scroll from the Hobie 16, sloop, Sea Ray, Boston Whaler, Piccard, and drone Orbit views out to the globe and back. Show world markers on hover, and fly down on double-click. Support globe pan, tilt, yaw, and zoom around the pointer.
- Start the drone with the full island collider set in the preview package.

## Verified in the benchmark

- Read the original DE440s kernel with the Modelica SPK parser. Compare indexing, cached and uncached position and velocity queries, and numerical agreement with Ephemerides.jl through `cargo xtask verify ephemeris-benchmark`. The Rumoca-generated native query passes the performance gate on the 20,000-epoch lunar workload, including amortized record decoding. [Method and timings](../infra/benchmarks/ephemeris/README.md)

## Open

- Run the rebuilt drone and combined survey packages with the shared Modelica collision inputs. The source FMU for the drone compiles with the world collision inputs and the contact check rejects the older, undersized package. Verify Hobie grounding against the current island.
- Connect continuous orbital zoom to the vehicle cameras in other georeferenced worlds and limit close zoom to authored detail. Improve atmosphere passage, volumetric cloud detail and culling, and regional imagery and elevation.
- Connect the baked RumPakStd star and Milky Way atlas to all renderers using the Modelica observer frame. Add a catalog of individual bright stars for atmospheric scintillation. Share ephemerides, lunar phases, and body state and orbital data through the Modelica library. Improve the Moon's appearance and orbit view.
- Connect the native ephemeris cache to the simulation clock and benchmark other bodies and query patterns as they are added.
- Add UTC, TAI, TT, UT1, and TDB conversions with pinned leap-second and Earth-orientation data. Add apparent sky positions for a surface observer, astronomical events, and lunar orientation and illumination.
- Support lunar and Martian missions in LunCoSim with inertial and rotating body-fixed state transformations, geodetic coordinates, state-to-orbital-element conversions, surface sites, and Sun visibility. Share those interfaces with gravity, terrain, contact, and Mars atmosphere models for descent and landing. Start with one repeatable lunar orbit-to-touchdown scenario using terrain in a pinned lunar frame. Record each data source's version, redistribution terms, and original scientific reference. [LunCoSim Modelica lander example](https://github.com/LunCoSim/lunco-sim), [NAIF lunar frames](https://naif.jpl.nasa.gov/pub/naif/toolkit_docs/Tutorials/pdf/individual_docs/23_lunar-earth_pck-fk.pdf), [LOLA topography](https://doi.org/10.1029/2010GL043751), [MOLA topography](https://doi.org/10.1029/2000JE001364), [NASA Mars-GRAM](https://ntrs.nasa.gov/citations/20240012934)
- Verify shared lighting and scene contents across Three.js and Modelica raster and ray modes. Includes sunset Sun and clouds, moonless sky and ambient light, lighthouse brightness, plants, rocks, shrubs, beach waves, and collision geometry.
- Verify the shared underwater optics, including per-ray refraction and caustics, water seen from below, volumetric fog, a usable split waterline, and dark artifacts near the surface.
- Verify spawning and displaying Hobie competitors and actors in the shared UI, including the character creator, and verify marine animal scale on both renderers.
- Verify the Hobie's bow wave shape, jib-foot color, and stay aliasing. Verify arrow-key free flight and loading progress contrast.
- Sustain 20 simulated seconds per wall second in one interactive Hobie 16 with rendering excluded from measurement. Verify agreement with the established model and cover shoreline contacts.

## Aircraft and control design

- [x] Add the English and SI F-16 plants, shared Modelica tables, and aircraft and vehicle tags. Verify both trajectories and compare against the pinned CasADi model.
- [x] Add F-16 operating-point and longitudinal and lateral analysis examples for Rumoca. Document transfer to MATLAB, python-control, Julia, and Modelica. [User guide](user-guide/src/simulation/f16-control-design.md)
- [ ] Add reusable bounded trim, residual and constraint reporting, operating-point sweeps, and named state-space export that carries the point, units, and sample period.
- [ ] Evaluate a terminal Modelica REPL based on the persistent compiler session and the same operations exposed by the Python binding and notebook cells.
- [x] Run the standalone Modelica trim in the user guide. Verify the browser result and Monaco syntax highlighting. Expose named linearization matrices to the notebooks and keep the native Python notebook available.
- [x] Run the F-16 notebook in JupyterLab Lite with the matching Rumoca Python wheel. Verify trim, linearization, and all five control plots in-browser.
- [x] Add a Modelica file launcher and live syntax diagnostics in JupyterLab Lite.
- [ ] Verify that Python can fetch and cache the complete Rumoca and MSL source packages in Pyodide.
- [ ] Verify Modelica-cell highlighting and compiler-backed completion in the JupyterLite preview. The prototype compiles a package with `%%modelica`, calls a function with NumPy input, and constructs the F-16 used by the downstream Python plots.
- [ ] Extend Python library calls to more Modelica types and external functions. Benchmark cold, warm, and batched calls before deciding which functions to precompile.
- [ ] Measure first and repeat load times on the published F-16 lab. Keep Julia as a native benchmark reference.
- [x] Add the F-16 exterior through the shared scene interface. Verify all 13 animated hinge poses, including gear and bay doors, in the simulator.
- [x] Add Purdue University Airport to RumPakStd with shared terrain, drawables, and building colliders. Verify the airborne F-16 scenario and catalog entries.
- [ ] Verify the Purdue Airport F-16 browser launch, controls, canopy, and cockpit instruments.
- [ ] Add gear contact and braking and verify F-16 takeoff and landing on Purdue's 6,600 × 150 ft runway 10/28. [FAA airport diagram](https://www.faa.gov/flight_deck/pilot_info/laf.pdf)
- [ ] Work through the public capability comparisons for ControlSystems.jl and ModelPredictiveControl.jl. Verify interoperable capabilities and implement gaps in the appropriate Rumoca package. [Coverage and benchmarks](control-capability-parity.md)
