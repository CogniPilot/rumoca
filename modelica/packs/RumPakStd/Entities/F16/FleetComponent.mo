// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.F16;
model FleetComponent "Apply the same condition to a flight input and its visible wake"
  input Real health "Remaining component integrity in percent";
  output Real damage "Fraction lost, for hitDamage";
  output Real damaged, detached;
equation
  damage=(100-health)/100;
  damaged=noEvent(if health<100 then 1 else 0);
  detached=noEvent(if health<=0 then 1 else 0);
end FleetComponent;
