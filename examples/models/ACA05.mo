// SPDX-License-Identifier: Apache-2.0
model ACA05 "Homogeneous finite-strain membrane under axial traction"
  parameter Real fractions[:] = {0,0.125,0.25,0.375,0.5,0.625,0.75,0.875,1} "Normalized grid stations along each side";
  parameter Real length(unit="m", min=1e-9) = 1;
  parameter Real width(unit="m", min=1e-9) = 0.4;
  parameter Real thickness(unit="m", min=1e-9) = 0.01;
  parameter Real young(unit="Pa", min=1) = 70e6;
  parameter Real poisson(unit="1", min=0, max=0.5) = 0.3;
  input Real totalForce(unit="N", min=0) = 0 "Tensile force integrated along the right edge";
  output Real axial[size(fractions,1),size(fractions,1)](each unit="m");
  output Real transverse[size(fractions,1),size(fractions,1)](each unit="m");
  output Real tipDisplacement(unit="m");
  output Real lateralContraction(unit="m");
  output Real leftReaction(unit="N");
protected
  Real strain[6](each unit="1");
  Real scaledForce(unit="1");
  Real axialStrain(unit="1");
  Real lateralStretchSquareChange(unit="1");
  Real lateralStrain(unit="1");
equation
  // Newton steps on the tensile branch of the nominal plane-stress equilibrium.
  scaledForce = 2*totalForce/(young*width*thickness);
  strain[1] = scaledForce/2;
  for k in 1:5 loop
    strain[k+1] = strain[k] -
      (strain[k]*(2 + strain[k]*(3 + strain[k])) - scaledForce)/
      (2 + strain[k]*(6 + 3*strain[k]));
  end for;
  axialStrain = strain[6];
  lateralStretchSquareChange = -poisson*axialStrain*(2 + axialStrain);
  lateralStrain = lateralStretchSquareChange/(sqrt(1 + lateralStretchSquareChange) + 1);
  for i in 1:size(fractions,1) loop
    for j in 1:size(fractions,1) loop
      axial[i,j] = axialStrain*length*fractions[i];
      transverse[i,j] = lateralStrain*width*fractions[j];
    end for;
  end for;
  tipDisplacement = axial[size(fractions,1),1];
  lateralContraction = transverse[1,size(fractions,1)];
  leftReaction = -young*width*thickness*axialStrain*(1 + axialStrain)*(2 + axialStrain)/2;
  annotation(Documentation(info="<html><p>This benchmark solves the homogeneous tensile branch of a rectangular plane-stress membrane made of isotropic St. Venant–Kirchhoff material. x is the load direction. The left edge fixes axial motion and its bottom-left node fixes lateral motion. The remaining in-plane components are free. The applied reference traction is uniform on the right edge. The axial stretch follows from the nominal traction and the lateral stretch imposes zero transverse stress. The Modelica mesh outputs sample the resulting affine in-plane displacement at each grid vertex.</p><p>Inputs must remain in the tensile range where the lateral stretch is positive. The benchmark uses axial engineering strains from 0.005 to 0.10. The returned left reaction is signed in the global axial direction.</p><p><a href=\"https://mooseframework.inl.gov/source/materials/lagrangian/ComputeStVenantKirchhoffStress.html\">St. Venant–Kirchhoff material formulation</a>.</p></html>"));
end ACA05;
