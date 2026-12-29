within RumPakStd.Entities.Rdd2;

// SPDX-License-Identifier: Apache-2.0

package Battery "Four-motor pack discharge"
  constant Real capacityAh = 1.5;
  constant Real avionics = 0.35;
  constant Real motors = 30;
  constant Real resistance(unit="Ohm") = 0.04;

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
  algorithm
    voltage := max(0, 4*(3.30 + 0.42*charge + 0.48*charge^8
      + 0.23*(1 - (1-charge)^10) - 0.23*charge) - packResistance*current);
    annotation(Inline=true);
  end terminalVoltage;
end Battery;
