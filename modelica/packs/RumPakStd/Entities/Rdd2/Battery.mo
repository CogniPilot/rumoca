within RumPakStd.Entities.Rdd2;

// SPDX-License-Identifier: Apache-2.0

package Battery "Four-motor pack discharge"
  constant Real capacityAh = 1.5;
  constant Real avionics = 0.35;
  constant Real motors = 30;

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
end Battery;
