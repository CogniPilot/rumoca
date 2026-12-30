# RDD2 airframe

Open [RDD2.blend](RDD2.blend) in Blender. Units are metres with X forward,
Y left and Z up. The origin is the body reference in the source SDF.
Select individual parts by vertex group in Edit Mode. The airframe uses
a packed eight-colour palette with a matching roughness and metallic map.
The two rotors with the same blade pitch share a mesh. Each hub has a
`_Sharp` child for resolved motion and a normally hidden `_Swept` child
with opacity sampled from the blade over a full revolution. Leave
`_Swept` at zero scale when exporting.

Run `cargo lab-codegen --meshes-only` from the repository root with Blender
5.1 on `PATH`. This runs `rumoca-lab-codegen --meshes-only` and generates
`../Visualization/rdd2.glb` from [RDD2.blend](RDD2.blend). The binary glTF
contains all five meshes, materials, UVs and normals with **+Y Up**.
Keep the four rotor origins at the motor centres. Modelica sets their
world poses using the link order in [model.json](../../model.json).

| Node | Corner viewed from above, nose forward | Rotation |
| --- | --- | --- |
| RDD2_Prop_0 | Front right | Counterclockwise |
| RDD2_Prop_1 | Rear right | Clockwise |
| RDD2_Prop_2 | Rear left | Counterclockwise |
| RDD2_Prop_3 | Front left | Clockwise |

The [source assembly](https://github.com/CogniPilot/rdd2_simulator/tree/90ea8c29e4af3fae85d37596cacc671215ab2262/rdd2_gz_resource/models/rdd2)
supplied the frame, 5010 motors and both 1345 propeller shapes. The
motor stacks follow the flight model's nominal 250 mm arm. The mesh
retains the 60 mm hub height, 146.4 mm blade radius and 227.6 mm skid
drop. Update [Airframe.mo](../../Airframe.mo) and rerun
[AirframeContacts](../../Test/AirframeContacts.mo) when changing these
dimensions. The electronics and wiring are illustrative.

Copyright 2023 CogniPilot Foundation. Adapted under Apache-2.0.
