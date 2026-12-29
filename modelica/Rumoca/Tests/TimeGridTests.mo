// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model TimeGridTests "Event windows, tick rounding and probe coordinates"
  import G = Rumoca.DifferentialEquations.TimeGrid;
  import F = Rumoca.DifferentialEquations.FixedStep;
  Real step;
  Integer order, reuse;
  Real resolution = G.probeResolution(1,-0.125,1e-9);
equation
  (step,order,reuse) = F.defaults();
  assert(step == 0.001 and order == 4 and reuse == 200, "Default integrator settings");
  assert(G.sampleTolerance(0,0,1e-12) == 0 and G.sampleTolerance(0,1,1e-12) == 2e-12,
    "Use the schedule's resolution away from zero");
  assert(G.matches(1,1+1e-13,1e-12) and not G.matches(0,1e-20,1e-12),
    "Keep distinct near-zero ticks outside the coincidence window");
  assert(G.localSpacing(0.75,1,1.5) == 0.5 and G.withinUlps(1,0.5,1.5,0.25,1)
    and not G.withinUlps(1,0.25,1.5,0.25,1), "Respect the coarser spacing");
  assert(G.tickTime(1,3,4,2) == 1.75 and G.uncommittedTick(1.75,0.25,0.75,2) == 3
    and G.uncommittedTick(1.75,0.25,0.75,-1) == 2
    and G.uncommittedTick(1,0,1,9007199254740992.0) == -1, "Skip an already committed tick");
  assert(G.precedingTick(1.25,0.5,0.5) == 1 and G.precedingTick(0,1,0.5) == 0,
    "Stay on the nonnegative clock lattice");
  assert(G.nextTick(1,0,0.25,4,0.5) == 7 and G.nextTick(1,0,0.25,5,0) == 6,
    "Advance beyond both the previous tick and the coincidence window");
  assert(G.nearestTick(1.25,0.5,0.5) == 2 and G.nearestTick(0.25,0.5,0.5) == -1,
    "Round positive and negative half ticks away from zero");
  assert(resolution == 0.125 and G.leftProbe(1,0.999,resolution) == 0.75
    and G.leftProbe(1,0.999,0) == 0.999, "Stay on the left of an event");
  assert(G.eventStepCap(-1e-5) == 1e-5 and G.eventStepCap(0) == 1e-9
    and G.eventStepCap(1) == 1e-3, "Respect both trial step bounds");
end TimeGridTests;
