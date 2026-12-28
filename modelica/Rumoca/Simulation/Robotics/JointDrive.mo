// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.Simulation.Robotics;
block JointDrive "Direct motor, velocity or position feedback in local joint coordinates"
  parameter Real gain=1;
  parameter Real stiffness=0;
  parameter Real damping=0;
  parameter Real commandRange[2]={-Modelica.Constants.inf,Modelica.Constants.inf};
  parameter Real effortRange[2]={-Modelica.Constants.inf,Modelica.Constants.inf};
  input Real command;
  input Real angle;
  input Real velocity;
  output Real effort;
protected
  Real target;
  Real requested;
equation
  target=min(commandRange[2],max(commandRange[1],command));
  requested=gain*target-stiffness*angle-damping*velocity;
  effort=min(effortRange[2],max(effortRange[1],requested));
end JointDrive;
