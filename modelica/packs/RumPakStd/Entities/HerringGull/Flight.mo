// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.HerringGull;
model Flight "Control the gull in the air or on the water"
  extends Rumoca.Simulation.Robotics.InteractiveScenario(redeclare model PlatformType=System,
    system(pilot={1-patrol,climb,bank,effort},glideOnly=glide));
  input Real patrol(min=0,max=1)=0;
  input Real climb(min=-1,max=1)=0,bank(min=-1,max=1)=0,effort(min=-1,max=1)=0;
  input Real glide(min=0,max=1)=0;
  output Real height=system.height;
  output Real speed=system.surfaceSpeed;
  output Real climbRate=system.climbRate;
  output Real power=system.power;
  output Real roll=system.roll;
  output Real immersion=system.immersion;
end Flight;
