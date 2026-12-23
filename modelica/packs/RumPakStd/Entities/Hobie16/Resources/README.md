# Hobie 16 visuals

[`Source/Hobie16.blend`](Source/Hobie16.blend) is the editable visual source. It has separate collections for the hulls and frame, sails, and rigging, with packed textures and metre units. The `HobieHulls` node identifies the two hulls and crossbeams that Ocean uses with its live Modelica sail surfaces.

[`Source/Hobie16.FCStd`](Source/Hobie16.FCStd) contains editable hull solids built from 55 cross-sections of the original mesh. Open **Dimensions** to change length, beam, depth, rocker, or hull spacing. Expand **Hull master** to edit an individual station in Sketcher. The starboard hull follows the same station edits. Toggle **Original mesh reference** to compare with the imported geometry.

The crossbeams and mast are simplified CAD parts with editable dimensions. The sails and rigging are available as meshes in the reference group and in Blender. To apply a CAD edit to the simulator, update the Blender source and export the GLB.

To regenerate the CAD source from the Blender file, run the following from the repository root. Then run `Source/build-cad.py` in FreeCAD's Python console with both environment variables set.

```sh
hobie="$PWD/modelica/packs/RumPakStd/Entities/Hobie16/Resources"
export HOBIE_CAD_REFERENCE=/tmp/hobie-cad-reference.json
export HOBIE_CAD_OUTPUT=/tmp/Hobie16.FCStd
blender --background "$hobie/Source/Hobie16.blend" \
  --python "$hobie/Source/export-cad-reference.py" -- "$HOBIE_CAD_REFERENCE"
```

Export the same rigged GLB for both worlds from the repository root.

```sh
hobie=modelica/packs/RumPakStd/Entities/Hobie16/Resources
blender --background "$hobie/Source/Hobie16.blend" \
  --python "$hobie/Source/export.py" -- \
  modelica/packs/RumPakStd/Entities/Hobie16/Resources/Visualization/hobie-rigged.glb
```

[City's Modelica placement](../../../Worlds/City/HobiePlacement.mo) declares the GLB URI and publishes mesh ID 1 through the Render system. The runtime build resolves the declaration against the assembled Modelica library and packages the asset in its mesh table. [The grounded model](../Grounded.mo) supplies the separate collision footprint for road traffic.
