// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.Simulation.Robotics;
block SampledJointDrive "Joint control with a clamped integral contribution and finite-difference derivative"
  parameter Real period(min=1e-12,unit="s")=0.001;
  parameter Boolean speedControl=false;
  parameter Real kp=1, ki=0, kd=0, feedforward=0;
  parameter Real integralRange[2]={-1,1};
  parameter Real effortRange[2]={-1000,1000};
  input Real command;
  input Real angle;
  input Real velocity;
  discrete output Real effort(start=0,fixed=true);
protected
  discrete Real error(start=0,fixed=true);
  discrete Real integral(start=0,fixed=true);
  discrete Real raw;
algorithm
  when sample(0,period) then
    error := (if speedControl then velocity else angle)-command;
    integral := pre(integral)+ki*error*period;
    if integralRange[1]<=integralRange[2] then
      integral := max(integralRange[1],min(integralRange[2],integral));
    end if;
    raw := feedforward-kp*error-integral-kd*(error-pre(error))/period;
    effort := if effortRange[1]<=effortRange[2] then max(effortRange[1],min(effortRange[2],raw)) else raw;
  end when;
end SampledJointDrive;
