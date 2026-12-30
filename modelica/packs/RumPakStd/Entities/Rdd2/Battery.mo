within RumPakStd.Entities.Rdd2;

// SPDX-License-Identifier: Apache-2.0

package Battery "4S 5 Ah LiPo with a cubic motor power estimate and load sag"
  constant Integer cells = 4;
  constant Real capacityAh(unit="A.h") = 5.0;
  constant Real avionics = 0.35;
  constant Real motors(unit="A") = 52 "Estimated combined current at rated rotor speed";
  constant Real resistance(unit="Ohm") = 0.028 "Estimated DC resistance of the charged pack";

  function currentDraw "Total pack current"
    input Real rotorFraction[4];
    input Real idle = avionics;
    input Real full = motors;
    output Real current(unit="A");
  algorithm
    current := idle;
    for i in 1:4 loop
      current := current + full/4 * min(1, abs(rotorFraction[i]))^3;
    end for;
    annotation(Inline=true);
  end currentDraw;

  function terminalVoltage "Four series LiPo cells under load, with a knee near empty"
    input Real charge(unit="1", min=0, max=1);
    input Real current(unit="A");
    input Real packResistance(unit="Ohm") = resistance;
    output Real voltage(unit="V");
  protected
    Real q, openCell, effectiveResistance;
  algorithm
    q := min(1, max(0, charge));
    openCell := 3.25 + 0.34*(1-(1-q)^18) + 0.36*q + 0.25*q^6;
    effectiveResistance := packResistance*(1 + 0.85*(1-q)^3);
    voltage := max(0, cells*openCell - effectiveResistance*max(0,current));
    annotation(Inline=true);
  end terminalVoltage;
end Battery;
