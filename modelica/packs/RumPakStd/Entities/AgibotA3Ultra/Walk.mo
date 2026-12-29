// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.AgibotA3Ultra;
model Walk "Command a kinematic A3 on the selected terrain without a policy runner"
  extends Rumoca.Simulation.Robotics.InteractiveScenario(
    redeclare model PlatformType = Walker,
    system(velocity=pace,yawRate=spin));
  input Real stride(min=-1,max=1)=0;
  input Real turn(min=-1,max=1)=0;
  input Real brisk(min=0,max=1)=0;
  output Real speed(unit="m/s")=system.speed;
  output Real distance(unit="m")=system.distance;
  output Real steps=system.steps;
  output Real blocked=system.blocked;
protected
  Real pace(unit="m/s",start=0,fixed=true);
  Real spin(unit="rad/s",start=0,fixed=true);
equation
  der(pace)=(stride*(0.82+0.45*brisk)-pace)/0.15;
  der(spin)=(turn*1.4-spin)/0.1;
end Walk;
