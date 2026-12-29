// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model DifferenceGridTests "Regridding, prediction and dense output reproduce a quadratic"
  import G = Rumoca.DifferentialEquations.DifferenceGrid;
  import B = Rumoca.DifferentialEquations.BackwardDifferences;
  // x = t^2 at t = 2. Halve the interval, then take one step to t = 2.5.
  parameter Real previous[8] = {4,3,2,9,9,9,9,9};
  Real transform[5,5], row[8], w[2,5], prediction[2];
  Real trial[8], midpoint, rate, sampleLeft;
  Real anchored[8], correctedMidpoint, correctedRate;
  Real retry[2];
equation
  transform = G.regrid(2,0.5,1.0);
  row = G.transformRow(2,transform,previous);
  prediction = G.predict(2,row,B.harmonic);
  w = G.weights(2,-0.5);
  (trial,midpoint,rate) = G.extend(2,false,row,0.0,6.25,w);
  sampleLeft = G.interpolate(2,4,trial,G.weights(2,-0.75),0.25);
  (anchored,correctedMidpoint,correctedRate) = G.extend(2,true,row,0.25,6.5,w);
  retry = B.backtrack(1.0,0.5);
  assert(retry[1] < 1 and retry[2] == 0.25 and B.shift(0.5,2) == 0.25,
    "Backtracking must demand decrease while retaining the implicit shift");
  assert(B.startLimit(2,2.5,1) == 0.5 and B.midpointTime(2,0.5) == 2.25 and
    B.growthBoundary(2,0.5) >= 0.5, "Respect the bounded trial interval");
  assert(B.preferOrder(1,0.8,1,true,0.1) and not B.preferOrder(1,0.8,1,true,0)
    and not B.preferOrder(1,0.8,1,false,0.1), "Break ties only for a useful higher order");
  assert(row[1] == 4 and row[2] == 1.75 and row[3] == 0.5 and row[4] == 0,
    "The spacing change must retain the state and remove stale error estimates");
  assert(prediction[1] == 6.25 and prediction[2] == 2.5 and trial[2] == 2.25,
    "Predict the right endpoint and harmonic sum");
  assert(midpoint == 5.0625 and rate == 2.25 and sampleLeft == 4.515625,
    "Interpolate the same polynomial from either endpoint");
  assert(anchored[3] == 1 and correctedMidpoint == 5.125 and correctedRate == 2.5,
    "Anchor the correction to the left derivative");
end DifferenceGridTests;
