within RumPakStd.Entities.Rdd2;

// SPDX-License-Identifier: Apache-2.0

model InteractiveFlight "Fixed-step RDD2 flight for interactive simulation"
  extends PilotSession(redeclare model PlatformType = PilotSystem,
    system(armed=armed, stick=stick, collective=collective, flightMode=flightMode, cruise=cruise));
  input Real cruise(min=0,max=1)=0 "Horizontal and vertical speed boost in position hold";
  input Real flightMode(min=0,max=2)=0 "0 position hold, 1 auto level, 2 acro";
protected
  RadioLink radio(position=system.sites[1,:]-positionENU);
equation
  thrust = Airframe.thrustCoefficient * sum(system.rotorSpeed.^2);
  stateOfCharge = system.charge;
  batteryCurrent = Battery.currentDraw(system.rotorSpeed/Airframe.maximumSpeed);
  batteryVoltage = Battery.terminalVoltage(stateOfCharge,batteryCurrent);
  baseStationRssi = radio.baseStationRssi;
end InteractiveFlight;
