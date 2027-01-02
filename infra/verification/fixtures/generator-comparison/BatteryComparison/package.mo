within;
// SPDX-License-Identifier: Apache-2.0
// Adapted from RumPakStd.Entities.Rdd2.Battery. Fix the default parameters,
// expand integer powers as products and use generic bounded load inputs.
package BatteryComparison
  function currentDraw
    input Real x[4];
    output Real y;
  protected
    Real a;
  algorithm
    y := 0.35;
    for i in 1:4 loop
      a := min(1.0, abs(x[i]));
      y := y + 13.0 * (a*a*a);
    end for;
    annotation(Inline=true);
  end currentDraw;

  block Current
    parameter Real samplePeriod = 0.01;
    input Real x[4];
    output Real y(start = 0.0, fixed = true);
  algorithm
    when sample(0.0, samplePeriod) then
      y := currentDraw(x);
    end when;
  end Current;

  function terminalVoltage
    input Real x[2];
    output Real y;
  protected
    Real q, r, q3, r3, q6, r6, openCell, resistance;
  algorithm
    q := min(1.0, max(0.0, x[1]));
    r := 1.0 - q;
    q3 := q*q*q;
    r3 := r*r*r;
    q6 := q3*q3;
    r6 := r3*r3;
    openCell := 3.25 + 0.34*(1.0-r6*r6*r6) + 0.36*q + 0.25*q6;
    resistance := 0.028*(1.0 + 0.85*r3);
    y := max(0.0, 4.0*openCell - resistance*max(0.0, x[2]));
    annotation(Inline=true);
  end terminalVoltage;

  block Voltage
    parameter Real samplePeriod = 0.01;
    input Real x[2];
    output Real y(start = 0.0, fixed = true);
  algorithm
    when sample(0.0, samplePeriod) then
      y := terminalVoltage(x);
    end when;
  end Voltage;
end BatteryComparison;
