within RumPakStd.Entities.Rdd2;

// SPDX-License-Identifier: Apache-2.0

model InteractiveFlight "Fixed-step RDD2 flight for interactive simulation"
  extends PilotSession(redeclare model PlatformType = PilotSystem,
    system(armed=armed, stick=stick, collective=collective));
equation
  speed = sqrt(sum(system.velocity.^2));
  thrust = Airframe.thrustCoefficient * sum(system.rotorSpeed.^2);
  stateOfCharge = system.charge;
end InteractiveFlight;
