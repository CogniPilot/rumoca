# F-16 exterior and cockpit

The original single-seat airframe, cockpit, and matte gray material are distributed under the repository's license. Geometry is sized to the overall dimensions in the [U.S. Air Force F-16 fact sheet](https://www.af.mil/About-Us/Fact-Sheets/Display/Article/104505/f-16-fighting-falcon/). The model uses an original unmarked finish.

Photographic references are U.S. Air Force public-domain works. The exterior, landing gear, and inlet shape reference Staff Sgt. Kevin J. Gruenwald's [F-16 taxi photograph](https://www.dvidshub.net/image/9207595/f-16-fighting-falcon-prepares-taxi-out-take-off-tyndall-air-force-base). The canopy glazing and painted aluminum reference Tech. Sgt. Lionel Castellano's [F-16 cockpit inspection photograph](https://www.dvidshub.net/image/7014395/inspect-f-16-cockpit). See [DVIDS public-use terms](https://www.dvidshub.net/about/copyright). The appearance of U.S. Department of War visual information does not imply or constitute Department of War endorsement.

## Moving parts and flight instruments

The mesh exporter reads part names and hinge locations from [Rig.mo](../Rig.mo). [Exterior.mo](../Exterior.mo) publishes the world-space poses in the same order. Linked parts include leading-edge flaps, flaperons, stabilators, rudder, gear legs and doors, the canopy, and five cockpit instruments. [System.mo](../System.mo) supplies simulated actuator angles and the following flight states.

| Instrument | Model input |
| --- | --- |
| Airspeed | True airspeed in knots |
| Altimeter | Altitude above mean sea level, thousands of feet |
| Attitude indicator | Pitch and bank |
| Compass card | True heading |
| Power gauge | Engine power state, percent |

The cockpit is an original flight-instrument layout. Modelica computes the gauge poses from the simulated states. Flap, landing gear, and canopy commands actuate the visual rig.

## Bake

Regenerate the mesh with Blender 5.1 or a compatible glTF exporter.

```sh
blender --background --python-exit-code 1 --python Resources/build-exterior.py
```

[Materials](Materials) includes the matte aluminum source `painted-aluminum-v2-source.png` and the shipped albedo, tangent-space normal, and roughness textures. Run `python Resources/Materials/derive-maps.py` with Pillow installed to regenerate the upper skin, lower skin, and radome textures from that source.

The swept surfaces use smooth airfoil sections. The fuselage, radome, intake, canopy, and dorsal fairing use interpolated cross sections. The original landing gear link frames carry the tire, torque link, brace, and hydraulic detail meshes.
The engine loop uses a mono, crossfaded five-second excerpt of Soundsnap's
[Jet airplane take off with strong ground whoosh](https://opengameart.org/content/jet-airplane-take-off-with-strong-ground-whoosh).
The source page lists GPL 3.0. The [original WAV](https://opengameart.org/sites/default/files/295080-07-airplane_take_off-ground_woosh.wav)
and the [license text](Audio/LICENSE-engine-loop.txt) accompany the Opus derivative.
The airspeed loop uses band-limited synthetic pink noise.
