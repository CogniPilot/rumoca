// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model FixedStepTests "Grid clipping and explicit and linearly implicit Euler checks"
  import F = Rumoca.DifferentialEquations.FixedStep;
  Rumoca.DifferentialEquations.FixedStepMethods methods;
  parameter Real h = 1e-3;
  Real x[2], qv[2], bounds[2], retained[2];
  Boolean ok, acceptedSingular;
equation
  assert(F.gridCount(1.25,0.5) == 3 and F.gridCount(1.24,0.5) == 2 and
    F.gridCount(0.49999999999999994,1) == 0, "Round at half a step");
  assert(F.duration(0.375,F.gridTime(2,0.25)) == 0.125, "Resume at the original grid after an event");
  assert(methods.Midpoint.b * methods.Midpoint.c == 0.5 and
      methods.Midpoint.A[2,1] == methods.Midpoint.c[2],
    "The midpoint stage must advance by half a step");
  assert(sum(methods.Midpoint.b[i]*methods.Midpoint.c[i]^2 for i in 1:2) == 0.25 and
      sum(methods.Heun.b[i]*methods.Heun.c[i]^2 for i in 1:2) == 0.5,
    "The two second-order rules have different quadratures for t squared");
  bounds = F.interval(-1.0e16,1.0,2.0e16);
  assert(bounds[2] == 1, "A clipped step must end exactly at the requested coordinate");
  qv = F.cartesian(3,1,-2,0.25);
  assert(qv[1] == 3.125 and qv[2] == 0.5, "Drift uses the updated velocity");
  assert(F.linear(1,3,F.fraction(2,3,2.25)) == 1.5, "Check linear interpolation");
  assert(F.stageTime(-1e16,1e16,1,1) == 1, "Honor the exact final stage coordinate");
  assert(F.chord(1,3,0.25) == 1.5, "Chord between accepted states");
  assert(F.hermite(1,8,3,12,1,0.5) == 3.375, "Reproduce a cubic at the midpoint");
  (x,ok) = F.linearlyImplicit({1,0},{-1e6,1},[-1e6,0;1,-1],h);
  assert(ok and abs(x[1]-1/(1+1e6*h)) < 1e-14 and
    abs(x[2]-h/(1+1e6*h)/(1+h)) < 1e-14, "Stiff coupled Euler step");
  (retained,acceptedSingular) = F.linearlyImplicit({1,2},{1,1},[2,0;0,2],0.5);
  assert(not acceptedSingular and retained[1] == 1 and retained[2] == 2,
    "A singular iteration matrix must leave the starting state unchanged");
end FixedStepTests;
