// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model RootLocationTests "Continuous extension scan and bounded Illinois refinement"
  import R = Rumoca.DifferentialEquations.RootLocation;
  import F = Rumoca.DifferentialEquations.FixedStep;
  Real schedule, fraction, candidate, light, normal, reduced;
  Real count, point, bound, least, following, postRoot;
  Integer budget;
  Boolean interior, intervalOK, possible, distinct, agrees, crossed;
equation
  (crossed,postRoot) = R.transition(-1,0,0.01,false);
  assert(crossed and postRoot == 1, "Reaching the root enters the opposite side");
  assert(R.changed(0,0.1,0.01) and not R.changed(10,10.01,0.01), "Scale finite value changes");
  assert(R.initialTolerance(0) == 1e-12 and R.initialTolerance(0.5) == 0.5,
    "Retain an explicit tolerance above the initial event resolution");
  assert(R.zeroSide(true) > 0 and R.zeroSide(false) == -R.zeroSide(true),
    "Expose opposite domains for an exact zero");
  assert(R.delayDistance(0.5,0.25,-1) == -0.25 and R.delayDistance(0.125,1,1) == 0.125,
    "Select the nearer discontinuity and retain the interval orientation");
  assert(R.eventOrder(1,1-1e-13,0) and not R.eventOrder(1,0.5,0.1), "Bound event time inversions");
  (schedule,budget) = R.bracket(0,1,0.125,1);
  fraction = R.crossing(-1,3,1,1);
  (least,following) = R.earlier(0.125,2,fraction,true);
  (candidate,interior) = R.trial(0,1,0.125,2,0.25);
  (light,normal,reduced) = R.narrow(1,1,2,true,true);
  (count,intervalOK,possible) = R.grid(0,1,0.3);
  (point,distinct) = R.samplePoint(0,1,0.3,2,4,0.25);
  (bound,agrees) = R.agreement(2,0,0.125,0.01,0.125);
  assert(R.resolution(1,0.125,1,0.001) == 0.125 and
    R.tolerance(F.intervalRoundoff(1,0.01,100),0.01) > 0, "Use the experiment scale");
  assert(R.located(0,0.125,R.slidingGap(0.5,0.25)), "Check the sliding streak");
  assert(R.coincides(1,1,0) and R.located(0,0.125,0.125), "Include the exact boundary");
  assert(schedule == 2 and budget == 4, "Allow one evaluation beyond bisection");
  assert(fraction == 0.25 and least == 0.125 and following == 0.25, "Prefer the resolved chord");
  assert(R.preferred(least,following) == following and R.preferred(least,2) == least,
    "Use the earliest crossing when no indicator follows its chord");
  assert(R.scanDuration(1,2,0.25) == 0.25 and R.scanDuration(1,1.125,0.25) == 0.125 and
    R.untilEvent(1,0.25,1.125) == 0.125 and R.untilEvent(1,0.25,2) == 0.25 and
    R.advancedTime(1,2,0.25) == 1.25 and R.advancedTime(-1,1e-20,1) == 1e-20,
    "Limit scans at events and preserve the exact final time even after cancellation");
  assert(R.refinementTolerance(0.01,0.25,0.125) == 0.125 and
    R.refinementTolerance(0.01,0.25,1) == 0.25 and R.refinementTolerance(0.01,1,0) == 0.01,
    "Clamp the refinement tolerance to the scan width");
  assert(interior and candidate == 0.25 and R.followsChord(0,1,0.25,-1,3,0), "Locate a linear crossing");
  assert(light == 0.5 and normal == 1 and reduced == 1, "Halve the weight of the held end");
  assert(R.window(0.25,0.125,0.3125) == 0.3125, "Cap the simultaneous event window");
  assert(count == 4 and intervalOK and possible and point == 0.5 and distinct, "Respect the largest scan gap");
  assert(bound == 0.25 and agrees, "Respect the state nominal");
end RootLocationTests;
