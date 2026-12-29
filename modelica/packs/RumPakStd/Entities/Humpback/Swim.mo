// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Humpback;
model Swim "Swim or follow the autonomous routine in the selected world"
  extends Rumoca.Simulation.Robotics.SwimmingSession(
    redeclare model PlatformType=System,
    system(breach=breach));
  input Real breach(min=0,max=1)=0;
  output Real blowhole=system.blowhole;
  output Real thrust=system.thrust;
end Swim;
