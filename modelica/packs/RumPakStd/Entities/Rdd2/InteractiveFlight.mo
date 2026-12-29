within RumPakStd.Entities.Rdd2;

// SPDX-License-Identifier: Apache-2.0

model InteractiveFlight "Fixed-step RDD2 flight for interactive simulation"
  extends PilotSession(redeclare model PlatformType = PilotSystem,
    system(armed=armed, stick=stick, collective=collective));
protected
  RadioLink radio(position=system.sites[1,:]-positionENU);
equation
  speed = sqrt(sum(system.velocity.^2));
  thrust = Airframe.thrustCoefficient * sum(system.rotorSpeed.^2);
  stateOfCharge = system.charge;
  batteryVoltage = Battery.terminalVoltage(stateOfCharge,
    Battery.currentDraw(system.rotorSpeed/Airframe.maximumSpeed));
  baseStationRssi = radio.baseStationRssi;
end InteractiveFlight;
