// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.F16;
model ImpactSelection "Select the next camera impulse from an F-16 surface hit"
  input Real burst "One for a burst, zero for a spark";
  input Real part "Zero-based damage surface in the aircraft rig";
  input Real previousStrength "Strength of the last accepted impulse, or zero";
  input Real interval(unit="s") "Time since the last accepted impulse";
  output Real strength "Zero keeps the previous impulse active";
  output Real side "Port and starboard surfaces alternate, central parts have no lateral bias";
equation
  strength=noEvent(if burst>0 then 1 else if previousStrength>=1 and interval<1.25 then 0 else .46);
  side=noEvent(if part<0 or part>=4 then 0 else if part<1 or (part>=2 and part<3) then 1 else -1);
end ImpactSelection;
