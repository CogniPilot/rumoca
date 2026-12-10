# Piccard pressure housing

[Piccard.blend](Piccard.blend) contains the editable visual assembly with separate parts, bevel modifiers, and cable curves. [Piccard.FCStd](Piccard.FCStd) contains the same rigid part dimensions as editable FreeCAD boxes and cylinders, along with the cable centerlines. Both use X forward, Y port, and Z up. Blender uses metres and FreeCAD uses millimetres.

The [pinned FreeCAD and Blender export instructions](https://github.com/CogniPilot/ocean_web/blob/59b7035d3455ec6006d44530b943da3d7ae59112/assets-src/piccard/README.md) reproduce the pressure housing from the original shared dimensions and Modelica thruster mounts. The exporter stores the six mount axes on `PiccardFrame` and maintains the pickup plate as a separate mesh.

Verify the exported shell against the released FMU and the assembled vehicle geometry with Ocean Web's checks at [abbde1a6](https://github.com/CogniPilot/ocean_web/blob/abbde1a61cb44de3579c8c23f4d504054557f307/scripts):

```sh
node scripts/check-piccard-mounts.mjs
node scripts/check-sub-collision-view.mjs
```
