// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Rdd2.Test;
model AirframeContacts "The same geometry supports the skids on terrain and decks"
  import Frame = RumPakStd.Entities.Rdd2.Airframe;
  parameter RotorGeometry rotors = RotorGeometry();
  final parameter Real parts[Frame.partCount,8,3] =
    Frame.contactParts(rotors.positionBodyFlu_m, Frame.bladeRadius);
initial equation
  assert(abs(min(parts[:,:,3]) + Frame.skidDrop) < 1e-9, "Unexpected ground contact below the skids");
  for k in 1:4 loop
    assert(abs(min(parts[5+k,:,3]) + Frame.skidDrop) < 1e-9, "Skid clearance is inconsistent");
    assert(abs(sum(parts[5+k,:,2])/8 - sign(rotors.positionBodyFlu_m[k,2])*Frame.skidOffset) < 1e-9,
      "A deck support is on the wrong side");
    assert(min(parts[9+k,:,3]) < Frame.hubHeight and max(parts[9+k,:,3]) > Frame.hubHeight,
      "Propeller envelope misses its hub");
  end for;
end AirframeContacts;
