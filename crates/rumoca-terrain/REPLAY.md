# Replaying street activity

Each route in `activity.json` represents one ambient pedestrian or vehicle.
Lab samples it at an absolute simulation time. A client can seek, skip frames,
or load a car mesh late without integrating motion from a previous frame.

## Watch the same streets live

Start the [native player](README.md) with an indexed survey, an entity
and `--traffic-host 127.0.0.1:48632`. For example, after installing
the paired Tapawingo survey, run

```sh
cargo lab-bevy --root "$lab_root" --assets "$web_root/sim/assets" \
  --rumoca "$RUMOCA" --sessions "$web_root/sim/sessions" \
  --world TapawingoSurvey --spawn park --entity Rdd2 \
  --traffic-host 127.0.0.1:48632
```

Open the same survey in Lab and append
`&traffic=ws%3A%2F%2F127.0.0.1%3A48632%2Ftraffic` to the simulation URL.
A second native player can use `--traffic-follow ws://127.0.0.1:48632/traffic`
in place of the host flag. The example stays on the local machine.
The read-only WebSocket listener has no authentication. Use a trusted
transport for remote observers. Leaving out these options keeps the
existing single-player clock.

The host sends committed simulation seconds and solar elevation (the
vertical component of the sun direction), with a generation and tick.
It sends a changed sample at most every 50 ms during playback. A late
join receives the latest snapshot even while paused. Respawning starts
a new generation. Modelica `StreetView.Admission` filters old frames and
`StreetView.Clock` interpolates between accepted samples, holding at the
latest one. Network delays can put two displays at different points in
that interval. Compare actors at the same sampled time and sunlight.

The browser canvas exposes `data-traffic-status`, `data-traffic-generation`
and `data-traffic-tick`. With a connected observer, press F7 in the host
and check that the observer holds its tick. Press Home and check that
the next generation starts at tick one. Press F7 to resume. Stopping
the host hides its actors until reconnection. A different terrain or rule
digest rejects the stream. For a browser observer, the status then reads
`mismatch`. Older exports without indexed actor metadata support solo use.

## Inputs for a shared replay

* Pin the survey coordinate frame, exact `activity.json` bytes and versions of
  [StreetView](../../modelica/Rumoca/Rendering/StreetView.mo) and
  [VehicleFleet](../../modelica/Rumoca/Rendering/VehicleFleet.mo).
  Paired installs bind the decoded route bytes and the models those routes
  use to the terrain ID. Walkers share the existing `Person.glb` rig from
  RumPakStd. Cars use the survey's `vehicle.glb`. Each host derives the
  required models from the routes, checks the list in the index and verifies
  each model on load. The live stream also binds both players to a digest
  of the two Modelica rule sources. External textures need separate pins.
* Preserve the unsigned 32-bit route `id`, `walk`, `speed`, `offset`,
  `activity` (night, day), `threshold`, ordered `points` and any `wheelTravel`.
  Points carry east, north and elevation in metres plus a strictly increasing
  station. The last point closes the loop. Vehicle stations encode cornering
  and passing delays. Use the separate odometer samples for wheel animation.
  The ID seeds appearance and gait. Array index and draw order have no role.
* Supply elapsed simulation seconds since a common epoch and the vertical
  component of the world sun direction at that tick. Pausing freezes the
  simulation clock. Resetting or seeking selects the corresponding tick.
  Record the sun input or synchronize the geographic site, solar clock,
  date and time controls that determine it. It governs presence and car lamps.
* The local camera controls visibility and vehicle detail. A culled actor
  resumes at the current absolute time. Compare actor state by route ID
  before culling when viewers have different cameras.

## Check the contract

With `RUMOCA` set as in [the build instructions](README.md), run

```sh
cargo test --manifest-path crates/rumoca-terrain/Cargo.toml --bin rumoca-terrain -- activity::replay::
```

The test bakes four sloping blocks in opposite street orders, checks the
exported bytes and decodes them as both hosts do. It compares fresh binary
searches against a per-route cursor in reverse draw order, including seeks
across laps, daylight changes, a restart and all three car detail levels.
It checks the shared Modelica projections in one Rust process. It does not
assert pixel equality or bitwise identity across rendering backends.

The staged replay also compares the generated JavaScript and Rust projections
on real survey routes. Set `RUMOCA_LAB_SITE` to the staged directory containing
`library/models` and `sim`. Use the same checkout to generate both sets of
projections.

```sh
cargo test --release --manifest-path crates/rumoca-terrain/Cargo.toml \
  --bin rumoca-terrain activity::replay:: -- --include-ignored --nocapture
```

The test reads the indexed route file, including compressed exports.
It samples eight times, including a rewind, and checks the segment cursor,
world pose, pedestrian joints, wardrobe selection, and vehicle detail, wheel
travel and lights. It compares numeric rendering inputs, independent of GPU
output.

For a live connection test with Node 24, set `RUMOCA_TERRAIN_TILES` to
the native Tapawingo visualization directory from the build instructions
and `RUMOCA_LAB_SITE` to the matching web directory. This test starts a
loopback publisher on an ephemeral port, joins it from the staged browser
code and compares every route's occupancy and station at twilight.

```sh
cargo test --locked --manifest-path crates/rumoca-lab-bevy/Cargo.toml \
  --features desktop --bin rumoca-lab-bevy staged_observer_matches_native_at_twilight \
  -- --ignored --nocapture
```

The three Indiana reference surveys have 360 pedestrian routes and 340
vehicle routes. At eight samples each, 2,363 observations were active and
3,237 were inactive. The two projections agreed on the active set, position
and vehicle outputs. Joint and quaternion components differed by at most
2.23 × 10⁻¹⁶. The sample counts include repeated times and the rewind.

## Multiplayer work remaining

The stream covers ambient cars and pedestrians. Flight controls, player
positions, sky, weather and scene lighting remain local. Interactive
collisions, ownership and driver reactions to players would require a
shared simulation protocol. Lockstep physics also needs numeric tolerances
or quantization and verification across hosts.
