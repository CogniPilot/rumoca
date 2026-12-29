// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.F16;
model FleetObservation "Convert a committed cockpit sample to formation telemetry"
  input Real hudHeading(unit="deg"), hudPitch(unit="deg");
  input Real height(unit="m"), crashTime(unit="s");
  input Real terrain, pullUp;
  output Real heading(unit="rad"), pitch(unit="rad");
  output Real crashed, onRunway, climbed, low, terrainAlert;
protected
  constant Real radiansPerDegree=0.017453292519943295;
equation
  heading=hudHeading*radiansPerDegree;
  pitch=hudPitch*radiansPerDegree;
  crashed=noEvent(if crashTime>=0 then 1 else 0);
  onRunway=noEvent(if height<8 then 1 else 0);
  climbed=noEvent(if height>110 then 1 else 0);
  low=noEvent(if height<15 then 1 else 0);
  terrainAlert=noEvent(if terrain>0 or pullUp>0 then 1 else 0);
end FleetObservation;
