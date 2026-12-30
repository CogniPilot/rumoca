within RumPakStd.Entities.Rdd2;
model Telemetry "Estimated flight battery voltage and base-station received signal strength"
  extends RadioLink;
  parameter Real packCapacityAh = Battery.capacityAh;
  parameter Real packResistance(unit="Ohm") = Battery.resistance;
  parameter Real avionicsCurrent(unit="A") = Battery.avionics;
  parameter Real maxMotorCurrent(unit="A") = Battery.motors "All four motors combined";
  input Real rotorFraction[4] "Rotor speeds relative to rated maximum";
  output Real stateOfCharge(unit="1", min=0, max=1) "Remaining fraction of the flight battery";
  output Real batteryVoltage(unit="V");
  output Real current(unit="A");
protected
  Real charge(start=1, fixed=true);
  Real discharge(unit="1/s");
equation
  current = Battery.currentDraw(rotorFraction, avionicsCurrent, maxMotorCurrent);
  discharge = current / (3600*packCapacityAh);
  der(charge) = if noEvent(charge > 0) then -discharge else 0;
  stateOfCharge = max(0, min(1, charge));
  batteryVoltage = Battery.terminalVoltage(stateOfCharge, current, packResistance);
end Telemetry;
