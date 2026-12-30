// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model EventSensitivityTests "Guard localization, fixed-time tangents and transposed event updates"
  import E = Rumoca.DifferentialEquations.EventSensitivity;

  function bounced "Height and velocity after one bounce at a fixed clock"
    input Real launch;
    output Real state[2];
  protected
    Real speed, remaining;
  algorithm
    speed := sqrt(launch^2 + 2*9.81*5);
    remaining := 1.1 - (launch + speed)/9.81;
    state := {0.8*speed*remaining - 9.81*remaining^2/2,0.8*speed - 9.81*remaining};
  end bounced;

  function movingSurface "Reset R = 0.8*x + 0.2*t - 0.4*p at x = 0.5*t + p"
    input Real p;
    output Real terminal;
  protected
    Real at;
  algorithm
    at := (0.005-p)/2;
    terminal := 0.8*(0.005-1.5*at) + 0.2*at - 0.4*p + (0.020-at);
  end movingSurface;

  parameter Real g=9.81;
  parameter Real single=2.0^(-24);
  parameter Real doublePrecision=2.0^(-53);
  parameter Real incoming=-sqrt(2*g*5);
  parameter Real impact=-incoming/g;
  parameter Real jump[2]={-1.8*incoming,-1.8*g};
  parameter Real seed[2]={3,-2};
  parameter Real delta=1e-5;
  function checkGuard "Check a complete guard query with common tolerances"
    input Real h, values[:,2], rates[size(values,1),2];
    input Integer expected;
    input Boolean isolated;
    input Real offset, slope=0;
    output Boolean correct;
  protected
    Real elapsed, rate;
    Integer surface;
    Boolean regular;
  algorithm
    (elapsed,surface,rate,regular) := E.firstCrossing(h,values,rates,1e-12,1e-12,1e-8);
    correct := surface == expected and regular == isolated and
      abs(elapsed-offset) < 1e-12 and abs(rate-slope) < 1e-9;
  end checkGuard;

  Real shifted[1], eventShift, movingSeed;
  Real after[2], atClock[2], finite[2], dt, guardBar, unchanged[2], dtSmooth;
equation
  assert(E.clearInterval(0.02,0.006,0.006,-0.8,0.8,0.0001,single) and
    E.clearInterval(0.02,-0.006,-0.006,0.8,-0.8,0.0001,single),
    "All four Bernstein controls stay strictly on one side");
  assert(not E.clearInterval(0.02,0.003,0.003,-0.8,0.8,0,single) and
    not E.clearInterval(0.02,0.004,0.004,-0.8,0.8,0,single) and
    not E.clearInterval(0.02,0.005,0.005,-0.8,0.8,0,single),
    "A crossing, a grazing root and a positive cubic with mixed controls need a full query");
  assert(not E.clearInterval(1,0,1,0,1,0,single) and
    not E.clearInterval(1,1,0,-1,-1,0,single) and
    not E.clearInterval(1,1e-10,1,1e-12,1,1e-10,single),
    "Neither a consumed start nor an unresolved endpoint can be discarded");
  assert(not E.clearInterval(1,1,1,-2.9999999,0,0,single) and
    E.clearInterval(1,1,1,-2.9999999,0,0,doublePrecision) and
    not E.clearInterval(1,1,1,0,0,0,0),
    "Cancellation requires an allowance on endpoint scale at the executing precision");
  assert(checkGuard(0.02,[0.003,0.003],[-0.8,0.8],1,true,0.005,-0.4),
    "A complete contact lies between the two positive samples");
  assert(checkGuard(0.02,[0,0.001],[-0.15,0.25],1,true,0.015,0.15),
    "An isolated start zero is consumed, but release is still detected");
  assert(checkGuard(0.02,[0.004,0.004],[-0.8,0.8],1,false,0.01),
    "A grazing root does not have an ordinary time derivative");
  assert(checkGuard(0.02,[0.005,0.005],[-0.8,0.8],0,false,0.02),
    "Positive minimum has no crossing");
  assert(checkGuard(1,[-0.08,0.08],[0.66,0.66],1,true,0.2,0.18),"First of three roots");
  assert(checkGuard(1,[1,-1;2,-2],[-2,-2;-4,-4],1,false,0.5,-2),
    "A simultaneous contact has no unique update");
  assert(checkGuard(1,[1,-1;1,-3],[-2,-2;-4,-4],2,true,0.25,-4),"Earliest guard wins");
  assert(abs(E.guardHorizon(0.02,0.05,1,9.81,0.001)-0.02)<1e-12 and
    abs(E.guardHorizon(0.02,0.005,1,0,0.001)-0.004)<1e-12 and
    abs(E.guardHorizon(0.02,0.0005,0,10,0)-0.01)<1e-12 and
    abs(E.guardHorizon(0.02,0.001,1,10,0.001))<1e-12,"Conservative guard durations");
  (after,dt) = E.forward({impact,-0.8},impact,jump,incoming,true);
  atClock = {after[1]+(1.1-impact)*after[2],after[2]};
  finite = (bounced(delta)-bounced(-delta))/(2*delta);
  assert(abs(dt-1/g)<1e-12 and max(abs(finite-atClock))<1e-8,
    "Perturb launch velocity and relocate impact before comparing the fixed clock");
  guardBar = E.guardAdjoint(seed,jump,incoming,true,0.5);
  assert(abs(seed*after + 0.5*dt - (seed*{impact,-0.8} + guardBar*impact))<1e-12,
    "Forward and reverse products include a direct loss on event time");
  (shifted,eventShift) = E.forward({-0.4},-1,{2},-2,true);
  movingSeed = E.guardAdjoint({1},{2},-2,true);
  assert(abs(eventShift+0.5)<1e-12 and abs(shifted[1]-(-0.4-movingSeed))<1e-12 and
    abs(shifted[1]-(movingSurface(0.002+delta)-movingSurface(0.002-delta))/(2*delta))<1e-9,
    "Time-dependent guard and reset retain their direct parameter terms");
  (unchanged,dtSmooth) = E.forward(seed,1,{0,0},-2,true);
  assert(max(abs(unchanged-seed))<1e-12 and abs(dtSmooth-0.5)<1e-12 and
    abs(E.guardAdjoint(seed,{0,0},-2,true))<1e-12,"Continuous flow needs no state correction");
end EventSensitivityTests;
