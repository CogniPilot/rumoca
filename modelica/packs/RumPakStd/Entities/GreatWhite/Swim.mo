// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.GreatWhite;
model Swim "Swim or follow the autonomous routine in the selected world"
  extends Rumoca.Simulation.Robotics.SwimmingSession(
    redeclare model PlatformType=System,
    system(drive=1,burst=burst));
  input Real burst(min=0,max=1)=0;
  output Real cadence=system.cadence;
  output Real thrust=system.thrust;
end Swim;
