// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
record Lens "An illuminated lens on an articulated mesh"
  String entity "Fully qualified class name";
  String lens "Mesh name, empty for a beam without a visible lamp";
  String power "Output driving the lens and its optional projected beam";
  String alternate="" "Power output used by earlier instrument panels";
  String color "sRGB hex";
  Real lift(unit="m")=0.008 "Displacement above the local mesh centre";
  Real diameter(unit="m")=0.36 "Apparent flare diameter";
  Real emission=2.8 "Emissive multiplier at full power";
  Real opacity=0.74 "Flare opacity at full power";
end Lens;
