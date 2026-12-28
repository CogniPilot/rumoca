// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model DenseOutputTests "Interpolation on one step and two consecutive steps"
  import D = Rumoca.DifferentialEquations.DenseOutput;
  Real slope;
  Real q[4];
  Real tail[2];
equation
  // x(t) = t^3 over [0,1].
  slope = D.dormandPrinceSlope(0,0.27,1.92,64/27,3);
  assert(D.dormandPrinceStartDefect(1,0,0.12,0.27,1.92,3) == 0 and
      abs(D.dormandPrinceStartDefect(0.5,-1,1,1,1,1)-35/384) < 1e-14,
      "A fresh step distinguishes smooth curvature from an isolated starting rate");
  q = D.shampine(slope,0,0.27,1.92,64/27,3,3);
  assert(abs(slope-1) < 1e-14 and
      abs(D.evaluate(0,1,0.25,q[1],q[2],q[3],q[4])-0.25^3) < 1e-14,
      "The single-step extension reproduces a cubic");
  // x(t) = t^5 over [-0.5,0] and [0,1].
  tail = D.hermiteTail(0.5,0.0625,0.25,1,-1,-3);
  assert(abs(D.evaluate(0,1,0.25,1,-1,-3,tail[1],tail[2])-0.25^5) < 1e-14,
      "Adjacent endpoint slopes reproduce a quintic");
  assert(abs(D.historyRatio(0.5,1)-0.5) < 1e-14 and D.historyRatio(1,0.25) <= 0,
      "Dense output uses only adjacent steps on comparable grids");
end DenseOutputTests;
