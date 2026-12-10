# Cabin cruiser windshield

The editable FreeCAD assembly and Blender scene depict the glazing of the original cabin cruiser in Ocean Web. The front openings use the existing cabin rake, and the side openings follow the Modelica pilothouse. Six panes sit in recessed seals with aluminum frames and stainless fasteners. The wiper mounts, moving blades, hull, and collision proxy are part of the simulator.

| File | Purpose |
| --- | --- |
| `assembly.json` | Frame corners, gasket and flange dimensions, and wiper-mount coordinates in metres |
| `CabinCruiserWindshield.FCStd` | Six CAD subassemblies with solids for the frames, seals, glazing and fasteners |
| `CabinCruiserWindshield.blend` | Editable tessellated parts and their material finishes |
| Ocean Web's [`viewer/assets/cabin-cruiser-windshield.glb`](https://github.com/CogniPilot/ocean_web/blob/abbde1a61cb44de3579c8c23f4d504054557f307/viewer/assets/cabin-cruiser-windshield.glb) | Browser asset with four material batches |

The coordinates come from [the original viewer geometry](https://github.com/CogniPilot/ocean_web/blob/abbde1a61cb44de3579c8c23f4d504054557f307/viewer/motorboat.mjs) and [the collision skin](https://github.com/CogniPilot/ocean_web/blob/abbde1a61cb44de3579c8c23f4d504054557f307/viewer/board/Shore.mo). The glass design and hardware are original simulator details. The assembly uses forward +X, port +Y and up +Z. FreeCAD stores millimetres, Blender stores metres, and the existing vehicle-shell loader converts glTF Y-up into the vehicle frame.

The [pinned CAD build and export instructions](https://github.com/CogniPilot/ocean_web/tree/59b7035d3455ec6006d44530b943da3d7ae59112/assets-src/cabin-cruiser-windshield) regenerate the editable assemblies and the runtime GLB.
