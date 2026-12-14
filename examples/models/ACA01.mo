// SPDX-License-Identifier: Apache-2.0
model ACA01 "OpenJFEM ACA01 static cantilever"
  parameter Integer elements(min=1)=32;
  parameter Real span=2;
  parameter Real young=70e9;
  parameter Real bendingInertia=3.33333333333e-9;
  input Real tipForce=0.1;
  Real displacement[elements+1];
  Real rotation[elements+1];
  Real moment[elements];
  output Real tipDisplacement=displacement[elements+1];
  output Real tipRotation=rotation[elements+1];
  output Real rootMoment=moment[1];
equation
  (displacement, rotation, moment) = Rumoca.FEA.cantilever(
    fill(span/elements,elements), fill(young*bendingInertia,elements),
    zeros(elements), tipForce);
end ACA01;
