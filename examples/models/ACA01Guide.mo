// SPDX-License-Identifier: Apache-2.0
model ACA01Guide "Statically determinate Euler–Bernoulli cantilever"
  parameter Real length[:](each unit="m", each min=1e-6) = fill(2/32,32)
    "Element lengths from the clamp to the tip; change 32 in both places to select a uniform mesh";
  parameter Real rigidity(unit="N.m2", min=1e-6) = 70e9 * 3.33333333333e-9;
  input Real tipForce(unit="N") = 0.1;
  input Real distributedLoad(unit="N/m") = 0;
  Real shear[size(length,1)+1](each unit="N");
  Real moment[size(length,1)+1](each unit="N.m");
  output Real displacement[size(length,1)+1](each unit="m");
  output Real rotation[size(length,1)+1](each unit="rad");
  output Real rootMoment(unit="N.m") = moment[1];
equation
  shear[size(length,1)+1] = tipForce;
  moment[size(length,1)+1] = 0;
  displacement[1] = 0;
  rotation[1] = 0;
  // Apply element equilibrium toward the clamp and integrate curvature toward the tip.
  for e in 1:size(length,1) loop
    shear[e] = shear[e+1] + distributedLoad*length[e];
    moment[e] = moment[e+1] + shear[e+1]*length[e] + distributedLoad*length[e]^2/2;
    rotation[e+1] = rotation[e] + (moment[e+1]*length[e] + shear[e+1]*length[e]^2/2
      + distributedLoad*length[e]^3/6)/rigidity;
    displacement[e+1] = displacement[e] + rotation[e]*length[e] + (moment[e+1]*length[e]^2/2
      + shear[e+1]*length[e]^3/3 + distributedLoad*length[e]^4/8)/rigidity;
  end for;
  annotation(Documentation(info="<html><p>Apply a tip force in newtons or a uniform load in newtons per metre to a clamped beam. The length array sets the mesh, starting at the clamp. With the default tip load alone, the last displacement is about 1.143 mm. This static example needs no external library.</p></html>"));
end ACA01Guide;
