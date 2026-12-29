// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model TrajectoryTests "History, checkpoint and objective identities"
  import H = Rumoca.DifferentialEquations.Trajectory;
  import C = Rumoca.LinearAlgebra.ColumnOperations;
  Real cubic, constantValue, cost, gradient, direct, derivative;
  Boolean smoothHistory, preserved;
equation
  (cubic,smoothHistory) = H.history({-1,0,2,3},{-1,0,8,27},1,0);
  (constantValue,preserved) = H.history({1,1.25,3},{7,7,7},1.3,7);
  (cost,gradient) = H.term(3,1,2,true);
  (direct,derivative) = H.term(-2,4,0,false);
  assert(smoothHistory and abs(cubic-1) < 1e-14, "Recover a cubic on unequal steps");
  assert(preserved and constantValue == 7, "A constant history stays exact");
  assert(H.nodeFraction(1,4) == 0.25 and H.checkpointWeight(1,2,0.25) == 0.75
    and H.checkpointWeight(2,2,0.25) == -0.125, "Reconstruct the quadratic checkpoint basis");
  assert(H.linear(1,3,2,6,2) == 4 and H.linear(1,3,2,6,4) == 6, "Bound the data interpolation");
  assert(H.reverseTime(1,3,2.5) == 1 and H.reverseTime(1,3,0.5) == 2.5, "Reverse time at checkpoints");
  assert(cost == 3 and gradient == -6 and direct == -8 and derivative == -2, "Differentiate both objectives");
  assert(C.orderedDot({gradient,derivative},{1,-1}) == -4, "Contract the objective gradient");
end TrajectoryTests;
