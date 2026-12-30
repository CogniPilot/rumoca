# Hobie 16 resources

[`Weights.mat`](Weights.mat) is the imported hull and rig inference checkpoint in MAT v4 format. [Trained.mo](../Surrogate/Trained.mo) declares the typed matrices and the SHA-256 of the teacher session. The [training benchmark](../../../../../../examples/benchmarks/hobie_surrogate/) documents the import and validation procedure.

## Visuals

[`Source/Hobie16.blend`](Source/Hobie16.blend) is the editable visual source. It has separate collections for the hulls and frame, sails, and rigging, with packed textures and metre units. The `HobieHulls` node identifies the two hulls and crossbeams that Ocean uses with its live Modelica sail surfaces.

[`Source/hull-livery.svg`](Source/hull-livery.svg) defines the hull graphics for both UV islands. To edit them, rasterize the SVG at its declared size, replace the packed **Hobie 16 hull livery** image in Blender, and export again. The sailcloth material uses a cutout for the clear windows.

[`Source/Hobie16.FCStd`](Source/Hobie16.FCStd) contains editable hull solids built from 55 cross-sections of the original mesh. Open **Dimensions** to change length, beam, depth, rocker, or hull spacing. Expand **Hull master** to edit an individual station in Sketcher. The starboard hull follows the same station edits. Toggle **Original mesh reference** to compare with the imported geometry.

The crossbeams and mast are simplified CAD parts with editable dimensions. The sails and rigging are available as meshes in the reference group and in Blender. To apply a CAD edit to the simulator, update the Blender source and export the GLB.

To regenerate the CAD source from the Blender file, run the following from the repository root. Then run `packages/lab/authoring/Entities/Hobie16/build-cad.py` in FreeCAD's Python console with both environment variables set.

```sh
hobie="$PWD/modelica/packs/RumPakStd/Entities/Hobie16/Resources"
export HOBIE_CAD_REFERENCE=/tmp/hobie-cad-reference.json
export HOBIE_CAD_OUTPUT=/tmp/Hobie16.FCStd
blender --background "$hobie/Source/Hobie16.blend" \
  --python packages/lab/authoring/Entities/Hobie16/export-cad-reference.py -- "$HOBIE_CAD_REFERENCE"
```

Export the same rigged GLB for both worlds from the repository root.

```sh
hobie=modelica/packs/RumPakStd/Entities/Hobie16/Resources
blender --background "$hobie/Source/Hobie16.blend" \
  --python packages/lab/authoring/Entities/Hobie16/export.py -- \
  modelica/packs/RumPakStd/Entities/Hobie16/Resources/Visualization/hobie-rigged.glb
```

[City's Modelica placement](../../../Worlds/City/HobiePlacement.mo) declares the GLB URI and publishes mesh ID 1 through the Render system. [The grounded model](../Grounded.mo) publishes the sail pivot poses and a collision footprint that includes the deployed rudders. The main and jib in this placement rotate in response to local apparent wind. The GLB contains the sheet fairlead and sail attachment nodes. The renderer binds the rope meshes to those endpoints.
