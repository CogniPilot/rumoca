// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Defender110;
package InstrumentGeometry "Gauge centers and ranges from the FreeCAD export"
  constant Real centers[2,3]={{-0.535,0.619,1.451},{-0.309,0.619,1.451}} "Right, forward, up in metres";
  constant Real ranges[2]={150*.44704,7000} "m/s and rpm";
  constant Real sweep=135*Modelica.Constants.pi/180 "Half sweep in radians";
end InstrumentGeometry;
