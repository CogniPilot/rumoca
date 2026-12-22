# Boston Whaler 190 artwork

`BostonWhaler190.FCStd` contains the hull’s sheer, chine and strake curves, the ruled panels that connect them, the transom and stem, and the swept stainless rails with their mounts. The hull stations use the 2027 190 Montauk specification’s 5.89 m length, 2.43 m beam and 16° deadrise at the transom. The broadside photo, scaled to that length and registered to the rub rail, sets the aft running keel, raked transom and upward sweep of both chine lines. Cross sections, rail dimensions and fittings use photo estimates. FreeCAD uses millimetres.

`BostonWhaler190.blend` contains the cockpit, seats, acrylic windshield and base mounts, T-top, outboard, and materials. It uses metres with the bow along +X, port along +Y and up along +Z. The transom bracket is fixed to the hull. The named `Outboard` and `Propeller` origins control the steering and shaft rotations in Ocean Web. The app attaches the committee flag, roof helipad and anchor to the boat.

The cockpit pivots use the same local axes. `SteeringWheel` rotates about X at the steering hub, with positive rotation clockwise as seen by the driver. `ThrottleLever` rotates about Y at the throttle spindle, with positive rotation toward the bow. `AnchorSwitch` and `BilgeSwitch` rotate about Y at their respective rockers, with positive rotation bringing the lower end toward the driver. The center of travel is zero for all four pivots.

The runtime asset is [`boston-whaler-190.glb`](../../Visualization/boston-whaler-190.glb). The [original FreeCAD and Blender workflow](https://github.com/CogniPilot/ocean_web/tree/59b7035d3455ec6006d44530b943da3d7ae59112/assets-src/boston-whaler-190) predates the 150 hp outboard cover. Edit the supplied Blender scene for that assembly.

To export a runtime copy in Blender 5.1, preserve world transforms when reparenting the propeller blade meshes directly to `Propeller`. Remove the empty blade groups, apply modifiers and join meshes by material within each pivot. Rotate the root `Boat` by −90° around X and export a GLB with +Y Up and animation export disabled. Keep the editable scene in its original Z-up frame.
