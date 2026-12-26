within RumPakStd.Entities.Rdd2;
model Telemetry "Estimated flight battery voltage and base-station received signal strength"
  parameter Real packCapacityAh = Battery.capacityAh;
  parameter Real packResistance(unit="Ohm") = 0.04;
  parameter Real avionicsCurrent(unit="A") = Battery.avionics;
  parameter Real maxMotorCurrent(unit="A") = Battery.motors "All four motors combined";
  parameter Real transmitterPowerDbm = 20;
  parameter Real transmitterGainDbi = 2;
  parameter Real receiverGainDbi = 2;
  parameter Real linkLossDb = 3;
  parameter Real frequency(unit="Hz") = 2.4e9;
  input Real position[3] "Aircraft position from the launch point, ENU metres";
  input Real rotorFraction[4] "Rotor speeds relative to rated maximum";
  output Real stateOfCharge(unit="1", min=0, max=1) "Remaining fraction of the flight battery";
  output Real batteryVoltage(unit="V");
  output Real baseStationRssi "Received power at the launch point in dBm";
protected
  Real charge(start=1, fixed=true);
  Real current(unit="A"), discharge(unit="1/s");
  Real range(unit="m");
equation
  current = Battery.currentDraw(rotorFraction, avionicsCurrent, maxMotorCurrent);
  discharge = current / (3600*packCapacityAh);
  der(charge) = if noEvent(charge > 0) then -discharge else 0;
  stateOfCharge = max(0, min(1, charge));
  // Four series LiPo cells, with a shallow discharge plateau and a knee near empty.
  batteryVoltage = max(0, 4*(3.30 + 0.42*stateOfCharge + 0.48*stateOfCharge^8
    + 0.23*(1 - (1-stateOfCharge)^10) - 0.23*stateOfCharge) - packResistance*current);
  // Free-space link estimate. The 1 m reference avoids the antenna near field.
  range = max(1, sqrt(position*position));
  baseStationRssi = transmitterPowerDbm + transmitterGainDbi + receiverGainDbi - linkLossDb
    - 20*log10(4*3.141592653589793*frequency*range/299792458);
end Telemetry;
