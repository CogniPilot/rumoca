// SPDX-License-Identifier: Apache-2.0
model ACA01Guide "OpenJFEM ACA01 with an adjustable tip load"
  parameter Integer elements(min=1)=32;
  parameter Real span=2;
  parameter Real young=70e9;
  parameter Real bendingInertia=3.33333333333e-9;
  parameter Real tipLoad=0.1 "Transverse load at the tip [N]";
  Real displacement[elements+1];
  Real rotation[elements+1];
  Real moment[elements];
  output Real tipDisplacement=displacement[elements+1];
  output Real tipRotation=rotation[elements+1];
  output Real rootMoment=moment[1];
equation
  (displacement, rotation, moment) = Rumoca.FEA.cantilever(
    fill(span/elements,elements), fill(young*bendingInertia,elements),
    zeros(elements), tipLoad);
end ACA01Guide;
