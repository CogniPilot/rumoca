// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
record Beam "Directed light in the entity's forward, left, up body frame"
  extends Lens(emission=4.0);
  Real forward(unit="m");
  Real left(unit="m");
  Real up(unit="m");
  String panOutput="" "Optional additional port-positive azimuth readout [rad]";
  String tiltOutput="" "Optional elevation readout [rad]";
  Real azimuth(unit="rad")=0.0 "Angle to port";
  Real dip(unit="rad") "Angle below forward";
  Real angle(unit="rad") "Outer half angle";
  Real core(unit="rad") "Inner half angle";
  Real distance(unit="m");
  Real intensity(unit="cd");
end Beam;
