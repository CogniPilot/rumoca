# Defender 110 visualization

The mesh and editable FreeCAD assembly come from CogniPilot Bundle Web
revision `290dee1efb1553ff00ce9f72fdf5c6ac8f13d194` (Apache-2.0).
`Visualization/defender-110.glb` is derived from
`public/scenery/park-suv-cad.glb` with separate running and dipped-beam
emitter materials and white reverse lenses. The chassis includes the cabin, glazing,
and spare tire. The four named road wheels have independent pivots in
front-left, front-right, rear-left, rear-right order, matching the Modelica
render links. The exported GLB uses metres with Y up and −Z forward.

The FreeCAD assembly and its generator are in `Source/`. To regenerate the
assembly and GLB, set `SUV_OUTPUT_DIR` to a scratch directory and run
`Source/model-park-suv.py` in FreeCAD's Python console. The generator writes
`park-suv.FCStd` and `park-suv.glb` there.

[Bundle Web source](https://github.com/jgoppert/bundle_web)

The simulator keeps Auto in daytime mode in City and Empty World, and in
dipped-beam mode at Coastal Drive's dusk. Position lamps and dipped or main
beam can also be selected manually. The stop lamps read the Modelica braking
signal, and the white reverse lamps follow the engaged gear. [Defender exterior lights handbook](https://www.lrdefender.org/exterior_lights_overview-53.html)
[Defender exterior lighting service description](https://www.lrdefender.org/exterior_lighting_description-857.html)
