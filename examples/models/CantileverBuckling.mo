// SPDX-License-Identifier: Apache-2.0
function weakAxisRoot "Smallest generalized eigenvalue of the single-element beam"
  input Real rotationalSpring;
  output Real eigenvalue;
protected
  Real k22;
  Real determinant;
  Real mixedTerm;
algorithm
  k22 := 4 + rotationalSpring;
  determinant := 12*k22 - 36;
  mixedTerm := 48 + 36*k22 - 36;
  eigenvalue := 2*determinant/(mixedTerm + sqrt(mixedTerm^2 - 540*determinant));
  annotation(Documentation(info="<html><p>Pass the tip spring stiffness scaled by beam length over flexural rigidity. The smaller dimensionless eigenvalue sets the first buckling load of this one-element approximation. Use zero for a free tip rotation.</p></html>"));
end weakAxisRoot;

model CantileverBuckling "One-element weak-axis cantilever buckling"
  parameter Real length(unit="m", min=1e-9) = 10;
  parameter Real young(unit="Pa", min=1) = 1e7;
  parameter Real weakInertia(unit="m4", min=1e-12) = 1/24;
  input Real compressivePreload(unit="N", min=1e-9) = 1;
  input Real tipRotationalStiffness(unit="N.m/rad", min=0) = 0 "Zero for the original free-end deck";
  output Real firstLoadFactor(unit="1");
  output Real eulerForce(unit="N");
  output Real criticalForce(unit="N");
  output Real normalizedFreeSlope(unit="1");
  output Real relativeResidual(unit="1");
  output Real normalizedMidpointDisplacement(unit="1");
protected
  Real reducedEigenvalue;
  Real springScale;
  Real elasticForce;
  Real elasticMoment;
  Real geometricForce;
  Real geometricMoment;
  Real forceResidual;
  Real momentResidual;
equation
  springScale = tipRotationalStiffness*length/(young*weakInertia);
  reducedEigenvalue = weakAxisRoot(springScale);
  normalizedFreeSlope = (12 - 36*reducedEigenvalue)/(6 - 3*reducedEigenvalue);
  elasticForce = 12 - 6*normalizedFreeSlope;
  elasticMoment = -6 + (4+springScale)*normalizedFreeSlope;
  geometricForce = reducedEigenvalue*(36 - 3*normalizedFreeSlope);
  geometricMoment = reducedEigenvalue*(-3 + 4*normalizedFreeSlope);
  forceResidual = elasticForce - geometricForce;
  momentResidual = elasticMoment - geometricMoment;
  relativeResidual = sqrt(forceResidual^2 + momentResidual^2)/
    (sqrt(elasticForce^2 + elasticMoment^2) + sqrt(geometricForce^2 + geometricMoment^2));
  criticalForce = 30*young*weakInertia*reducedEigenvalue/length^2;
  firstLoadFactor = criticalForce/compressivePreload;
  eulerForce = (3.141592653589793/2)^2*young*weakInertia/length^2;
  normalizedMidpointDisplacement = 0.5 - normalizedFreeSlope/8;
  annotation(Documentation(info="<html><p>The free-end displacement and rotation are the weak-axis coordinates of one cubic Hermite beam element with a clamped root. The smaller generalized eigenvalue gives the critical force in the presence of axial compression. The optional tip rotational spring is zero in the reference deck.</p><p><a href=\"https://people.duke.edu/~hpgavin/StructuralDynamics/StructuralElements.pdf\">Beam element matrices, sections 3.3 and 3.4</a>.</p></html>"));
end CantileverBuckling;
