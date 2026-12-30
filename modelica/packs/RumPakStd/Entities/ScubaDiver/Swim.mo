// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.ScubaDiver;
model Swim "Swim or follow the autonomous routine in the selected world"
  extends Rumoca.Simulation.Robotics.SwimmingSession(
    redeclare model PlatformType=System,
    system(trim=trim,vestValve=vestValve,lamp=lamp));
  input Real trim(min=0,max=1)=0,vestValve(min=-1,max=1)=0,lamp(min=0,max=1)=0;
  output Real remaining=system.remaining;
  output Real ambient=system.ambient;
  output Real breathingTime=system.breathingTime;
  output Real noStop=system.noStop;
  output Real ceiling=system.ceiling;
  output Real maxDepth=system.maxDepth;
  output Real volume=system.volume;
  output Real kick=system.kick;
end Swim;
