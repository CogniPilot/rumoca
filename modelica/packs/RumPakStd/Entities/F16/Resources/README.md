# F-16 exterior and cockpit

The original single-seat airframe, cockpit, and matte gray material use the [Apache License 2.0](../../../../../../LICENSE). Geometry is sized to the overall dimensions in the [U.S. Air Force F-16 fact sheet](https://www.af.mil/About-Us/Fact-Sheets/Display/Article/104505/f-16-fighting-falcon/). The model uses an original unmarked finish.

The modeled markings are fictional. The reference photographs are not included in the asset.

## Moving parts and flight instruments

The mesh exporter reads part names and hinge locations from [Rig.mo](../Rig.mo). [Exterior.mo](../Exterior.mo) publishes the world-space poses in the same order. Linked parts include leading-edge flaps, flaperons, stabilators, rudder, gear legs and doors, the canopy, and seven cockpit instruments. [System.mo](../System.mo) supplies simulated actuator angles and the following flight states.

| Instrument | Model input |
| --- | --- |
| Airspeed | True airspeed in knots |
| Altimeter | Altitude above mean sea level, thousands of feet |
| Attitude indicator | Pitch and bank |
| Compass card | True heading |
| Power gauge | Engine power state, percent |
| AOA | Angle of attack in degrees, hidden below 20 kt |
| VVI | Vertical velocity in thousands of feet per minute, positive up |

The cockpit is an original flight-instrument layout. Modelica computes the gauge poses from the simulated states. Flap, landing gear, and canopy commands actuate the visual rig.

## Bake

Run `cargo lab-codegen --meshes-only` from the repository root to build the
airframe and match equipment in `Resources/Visualization`. Desktop builds
embed their own copies. The Standard Pack release includes both finished meshes.

The two material sources are [the aluminum swatch](Materials/painted-aluminum-v4-source.png)
and [the cockpit atlas](Materials/cockpit-atlas.png). Use Blender 5.1 and Python
with Pillow. The exporter runs the material recipe in Blender's temporary
directory and embeds the finished textures in the GLB. Use a `python3` with
Pillow on `PATH`, or pass `--material-python /path/to/python3` to the recipe.
To check canopy travel and the wing fittings, run the recipe directly.

```sh
blender --background --python-exit-code 1 --python packages/lab/authoring/Entities/F16/build-exterior.py -- --check-travel
```

Add `--blend /tmp/F16.blend` to save a local editable copy with packed textures.
Use `--output /tmp/F16.glb` to inspect both GLB exports outside the pack.

The swept surfaces use smooth airfoil sections. The fuselage, radome, intake, canopy, and dorsal fairing use interpolated cross sections. The original landing gear link frames carry the tire, torque link, brace, and hydraulic detail meshes.

## Sound

The simulator build samples [CueSample.mo](../CueSample.mo) at 48 kHz to
produce the tracking, lock, incoming, chaff and flare sounds. The standard
release archive includes those Opus files.

### COM2 speech

[The pilot dialogue](../PilotDialog.mo) defines the eight voices, their
delivery and the sequence of calls in each recording. The optional live
speech pack and the recorded fallback use that same sequence. The equipment
manifest references this component by name. Both hosts reject inline cue
tables.

Run `cargo lab-codegen --pack-assets` to build the standard recordings.
The first run needs Node.js with npm, curl, Rust and FFmpeg with libopus.
It fetches the pinned Kokoro CPU model, its locked inference tools and the
four field recordings listed below. It may take several minutes. The build
caches each take under `target/lab-recordings` for both hosts.
With a populated cache, unchanged scripts and recipes build offline.

Changing the words, voice or speed regenerates the affected take. The build
feeds the samples through the live Modelica receiver, counts the 10 ms ticks
in each take, and encodes each pilot's bank as one Opus file. Both players
read the same offsets. The desktop binary embeds the clips, and the web
build and Standard Pack include them as audio resources.

For optional live browser speech, run these commands after building the pack.

```sh
npm ci --prefix packages/lab/authoring/speech
node packages/lab/authoring/speech/prepare.mjs target/speech
```

### Cockpit and exterior effects

[Source/cabin-hit.wav](Source/cabin-hit.wav) is a 3.4-second stereo impact
effect created for the cockpit. [Source/cabin-launch.wav](Source/cabin-launch.wav)
is a four-second mono excerpt starting at 4:58.267 in the
[MAG-12 AIM-9X Missile Shoot Exercise B-roll](https://www.dvidshub.net/video/858977/mag-12-aim-9x-missile-shoot-exercise-b-roll)
(DVIDS video 858977, file DOD_109244086).

The build edits these two lossless 48 kHz masters.
The cockpit hit retains both channels and 2.72 seconds starting at 193 ms.
The launch retains 0.89 seconds starting at 1.57 seconds. The
[CabinMix model](../CabinMix.mo)
removes rumble, softens the outside launch and fades the tails. Run
`cargo lab-codegen --pack-assets` to prepare both playable Opus clips offline.

The exterior sounds in [Audio](Audio) are mono edits of separate 48 kHz
stereo effects. The pack stores the finished Opus clips. The original stereo
takes are outside the repository.

| Clip | Source take | Use in [model.json](../model.json) |
| --- | --- | --- |
| `boom.opus` | `boom.wav`, 2.8 s | Explosion |
| `burst.opus` | `burst.wav`, 2.6 s | Sparks and part separation |
| `cannon.opus` | `cannon.wav`, 3.2 s | Cannon fire |
| `launch.opus` | `launch.wav`, 2.4 s | Exterior missile launch |

The [shared pack effects](../../../Resources/Audio/README.md) supply wind noise and the ground impact.

### Engine recordings

The F-16 engine layers use independently recorded field sounds released by their authors under [CC0 1.0](https://creativecommons.org/publicdomain/zero/1.0/). They represent the sound of a simulated aircraft across its power range. The original recordings do not identify precise thrust settings.

| Layer | Recordist and source | Extract |
| --- | --- | --- |
| Startup | ikbenraar, [Belgian F-16 startup](https://freesound.org/people/ikbenraar/sounds/322178/) | 0–17.5 s with the original acceleration and level envelope |
| Idle | ikbenraar, [Belgian F-16 startup](https://freesound.org/people/ikbenraar/sounds/322178/) | 18–25.5 s |
| Dry thrust | Sandermotions, [takeoff 1](https://freesound.org/people/Sandermotions/sounds/275990/) and [taxi](https://freesound.org/people/Sandermotions/sounds/276295/) | 22–29.5 s and 2–9.5 s |
| Afterburner | Sandermotions, [takeoff 4](https://freesound.org/people/Sandermotions/sounds/276296/) | 12.8–16.8 s and 39–43 s |

The starter plays once when the engine starts on the ground. Sessions with an already running engine begin at the current thrust level. Interior attenuation and filtering follow listener distance and canopy opening. This approximates a cockpit perspective from field recordings. The source does not document a microphone inside the canopy.

The [engine recipe](../../../../../../crates/rumoca-lab-codegen/src/recordings/engine.rs)
verifies the source hashes, equalizes the clips, levels the flybys and
crossfades half a second across each loop. [Controls.mo](../Controls.mo)
assigns pitch, attenuation and gain. To provision an offline build manually,
place the four high-quality MP3 previews under their original filenames in
the audio cache's `field` directory.
