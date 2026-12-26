// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model OceanCausticRay "Transport a directional solar ray through a patch of the water surface"
  input Real sunEast;
  input Real sunNorth;
  input Real sunUp "Vertical component of the unit vector toward the sun";
  input Real slopeEast "Derivative of surface height along east";
  input Real slopeNorth "Derivative of surface height along north";
  input Real depth(unit="m") "Vertical distance from entry to receiving height";
  output Real east(unit="m") "East displacement from entry to receiving height";
  output Real north(unit="m") "North displacement from entry to receiving height";
  output Real incidence "Projected irradiance transmitted through the patch";
protected
  Real waterIndex;
  Real normalLength;
  Real cosIncoming;
  Real cosTransmitted;
  Real normalTerm;
  Real transmittedUp;
  Real rayLength;
  Real sReflection;
  Real pReflection;
equation
  waterIndex = 1.333;
  normalLength = sqrt(1+slopeEast^2+slopeNorth^2);
  cosIncoming = min(1,max(0,(sunUp-slopeEast*sunEast-slopeNorth*sunNorth)/normalLength));
  cosTransmitted = sqrt(1-(1-cosIncoming^2)/waterIndex^2);
  normalTerm = (cosIncoming/waterIndex-cosTransmitted)/normalLength;
  transmittedUp = -sunUp/waterIndex+normalTerm;
  rayLength = max(0,depth)/max(1e-4,-transmittedUp);
  east = rayLength*(-sunEast/waterIndex-normalTerm*slopeEast);
  north = rayLength*(-sunNorth/waterIndex-normalTerm*slopeNorth);
  sReflection = (cosIncoming-waterIndex*cosTransmitted)/(cosIncoming+waterIndex*cosTransmitted);
  pReflection = (waterIndex*cosIncoming-cosTransmitted)/(waterIndex*cosIncoming+cosTransmitted);
  incidence = cosIncoming*(1-0.5*(sReflection^2+pReflection^2));
end OceanCausticRay;
