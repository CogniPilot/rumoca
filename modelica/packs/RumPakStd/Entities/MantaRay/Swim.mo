// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.MantaRay;
model Swim "Swim or follow the autonomous routine in the selected world"
  extends Rumoca.Simulation.Robotics.SwimmingSession(
    redeclare model PlatformType=System,
    system(breach=breach));
  input Real breach(min=0,max=1)=0;
  output Real cadence=system.cadence;
  output Real thrust=system.thrust;
  annotation(Documentation(info="<html>
<p>The breach request is a fraction from 0 to 1 and defaults to zero. Compare the reported
cadence and thrust across requests while holding the world conditions fixed.</p>
</html>"));
end Swim;
