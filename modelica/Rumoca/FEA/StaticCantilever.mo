// SPDX-License-Identifier: Apache-2.0
within Rumoca.FEA;
model StaticCantilever "Static bending and shear in a statically determinate cantilever"
  parameter Real length[:](each unit="m", each min=0) = {1}
    "Positive element lengths ordered from the clamp to the tip";
  parameter Real rigidity[size(length,1)](each unit="N.m2", each min=0) = fill(1,size(length,1))
    "Positive flexural rigidity EI of each element";
  parameter Real shearCompliance[size(length,1)](each unit="1/N", each min=0) = zeros(size(length,1))
    "Inverse effective shear rigidity 1/(GA_s), or zero for Euler–Bernoulli bending";
  parameter Real elementLoad[size(length,1)](each unit="N/m") = zeros(size(length,1))
    "Transverse base load per unit length, constant within each element";
  input Real tipForce(unit="N") = 0;
  input Real distributedLoad(unit="N/m") = 0 "Uniform increment to the base load";
  output Real displacement[size(length,1)+1](each unit="m")
    "Nodal displacement in the positive force direction";
  output Real rotation[size(length,1)+1](each unit="rad")
    "Nodal cross-section rotation, excluding the shear angle";
  output Real supportForce(unit="N") = -shear[1];
  output Real supportMoment(unit="N.m") = -moment[1];
protected
  Real load[size(length,1)](each unit="N/m");
  Real shear[size(length,1)+1](each unit="N");
  Real moment[size(length,1)+1](each unit="N.m");
equation
  shear[size(length,1)+1] = tipForce;
  moment[size(length,1)+1] = 0;
  displacement[1] = 0;
  rotation[1] = 0;
  for e in 1:size(length,1) loop
    load[e] = elementLoad[e] + distributedLoad;
    shear[e] = shear[e+1] + load[e]*length[e];
    moment[e] = moment[e+1] + shear[e+1]*length[e] + load[e]*length[e]^2/2;
    rotation[e+1] = rotation[e] + (moment[e+1]*length[e] + shear[e+1]*length[e]^2/2
      + load[e]*length[e]^3/6)/rigidity[e];
    displacement[e+1] = displacement[e] + rotation[e]*length[e] + (moment[e+1]*length[e]^2/2
      + shear[e+1]*length[e]^3/3 + load[e]*length[e]^4/8)/rigidity[e]
      + shearCompliance[e]*(shear[e+1]*length[e] + load[e]*length[e]^2/2);
  end for;
  annotation(Documentation(info="<html>
<p>A straight planar beam under small-deflection transverse loads with one
clamped end. Each interval has constant bending and shear properties.
The tip carries a transverse force and zero applied moment.</p>
<p>Element equilibrium recovers shear and moment from the tip toward the
clamp. Integrating curvature and shear strain from the clamp toward the
tip gives exact nodal values for the piecewise uniform loads.
Positive load and displacement share the same axis. The two support
outputs are the external force and moment on the beam.</p>
<p><a href=\"https://interactivetextbooks.citg.tudelft.nl/computational-modelling/structural_linear/timoshenko_md.html\">TU Delft Timoshenko beam equations</a></p>
</html>"));
end StaticCantilever;
