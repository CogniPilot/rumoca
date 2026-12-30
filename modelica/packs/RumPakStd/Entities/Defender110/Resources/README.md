# Defender 110 visualization and audio

The mesh and editable FreeCAD assembly come from CogniPilot Bundle Web
revision `290dee1efb1553ff00ce9f72fdf5c6ac8f13d194` (Apache-2.0).
The updated FreeCAD exporter produces `Visualization/defender-110.glb` with
separate running and dipped-beam emitter materials and white reverse
lenses. Each front housing has a recessed reflector, a convex projector
lens, a signature running light, and two outer indicator cells under a
clear cover. The chassis includes the cabin, glazing,
and spare tire. The four named road wheels have independent pivots in
front-left, front-right, rear-left, rear-right order, matching the Modelica
render links. The two cabin-gauge needles are the fifth and sixth render
links. Modelica positions them from absolute vehicle speed and engine RPM.
The conventional cluster uses a left-hand 150 mph speedometer, a right-hand
7,000 RPM petrol-engine tachometer with a redline, and a central information
panel. [Defender instrument panel service description](https://www.lrdefender.org/instrument_panel_cluster-737.html)

The exported GLB uses metres with Y up and −Z forward. The two door mirrors
and the interior mirror are separate planar meshes in the editable assembly.
Each door mirror uses the same rounded contour to cut the housing recess
and form the reflective glass.
Their GLB nodes carry the `planarMirror` aperture dimensions in metres. The
browser uses those planes to render live reflections in the driver view.

The editable FreeCAD assembly is in `Source/`. To regenerate the
assembly and GLB, set `SUV_OUTPUT_DIR` to a scratch directory and run
`packages/lab/authoring/Entities/Defender110/model-park-suv.py` in FreeCAD's Python console. The generator writes
`park-suv.FCStd`, `park-suv.glb`, and `InstrumentGeometry.mo` there. The
Modelica package records the same gauge pivots, dial ranges, and sweep as the
exported assembly.

[Bundle Web source](https://github.com/jgoppert/bundle_web)

The simulator keeps Auto in daytime mode in City and Empty World, and in
dipped-beam mode at Coastal Drive's dusk. Position lamps and dipped or main
beam can also be selected manually. The stop lamps read the Modelica braking
signal, and the white reverse lamps follow the engaged gear. [Defender exterior lights handbook](https://www.lrdefender.org/exterior_lights_overview-53.html)
[Defender exterior lighting service description](https://www.lrdefender.org/exterior_lighting_description-857.html)

The GLB export limits smoothing across sharp edges in the painted shell so
the wheel-well cuts keep their own normals.

## Driving audio

The Defender's Modelica plant supplies engine RPM and an estimate of tire slip
from the requested longitudinal and lateral forces and each wheel's normal load.
The slip estimate covers the rising region of the tire force curve up to peak
grip. Wheel rotation and vehicle motion still use the kinematic drive model.
The Modelica system publishes event counts for engine startup and suspension
bottom-out. The latter fires when a wheel first reaches maximum compression.

[model.json](../model.json) binds those outputs to the common audio system.
The engine loop plays at its recorded pitch at 2620 RPM, calibrated from the
approximately 87 Hz firing tone for a four-cylinder engine. The skid loop
fades in quietly when the estimated slip of a loaded tire exceeds 1.15 m/s
for about 0.2 s. The onset and decay follow the Modelica squeal signal.
The engine-start and suspension-impact clips play once per event.

The source recordings are in `Source/`. From the repository root, run
`python3 packages/lab/authoring/Entities/Defender110/build-drive-audio.py`
with FFmpeg and libopus installed to regenerate the effects. The script also
synthesizes the rolling tire loop as PCM. In `Resources/Audio`, encode this
intermediate with `ffmpeg -i tire-roll.wav -map_metadata -1 -bitexact -ar 48000 -c:a libopus -b:a 96k -compression_level 10 -y tire-roll.opus`.
Keep only the Opus clip in the packaged audio directory.

| Asset | Creator and source | License | Changes |
| --- | --- | --- | --- |
| Engine loop and start | [Car Engine Loop 96kHz, 4s by Iwan “qubodup” Gabovitch](https://opengameart.org/content/car-engine-loop-96khz-4s) | [CC BY 3.0](https://creativecommons.org/licenses/by/3.0/) | Mixed to mono, filtered, level-adjusted, and encoded as Opus. A slowed, faded excerpt supplies the startup transient. |
| Tire skid | [Car Tire Squeal Skid Loop by qubodup](https://opengameart.org/content/car-tire-squeal-skid-loop), from [a recording by audible-edge](https://freesound.org/people/audible-edge/sounds/71739/) | [CC BY 3.0](https://creativecommons.org/licenses/by/3.0/) | Filtered, level-adjusted, and encoded as mono Opus. |
| Suspension impact | [Car_door_SFX by looneybits](https://opengameart.org/content/cardoorsfx) | [CC0 1.0](https://creativecommons.org/publicdomain/zero/1.0/) | Door-close take filtered, level-adjusted, and encoded as mono Opus. |
