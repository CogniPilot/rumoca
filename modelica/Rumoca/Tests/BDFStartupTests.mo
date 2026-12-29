// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model BDFStartupTests "Startup decisions use a measured probe and a frozen Jacobian"
  import S = Rumoca.DifferentialEquations.BDFStartup;
  Real h, change, norm, spacing, shorter, trial, cap, uncapped;
  Real sums[2], predicted[2], edges[2], isolated[2], overlapping[2];
  Boolean rapid, valid, fixedMargin;
  Integer coordinate, unresolved;
  Real suggested, safety, quadratic, linear;
equation
  (suggested,safety,quadratic,linear) = S.firstGrid(0.125,1e6,1e-6,1,0.01);
  assert(suggested < 0.01 and linear == 0.01 and safety == 1 and quadratic == 0,
    "An unresolved probe permits only a first-order retry at the grid resolution");
  h = S.initialStep({1,0},{-1,0},{1,1},0,0.001);
  (change,rapid) = S.probe({0.875,0},{-0.875,0},{-1,0},{0.001,0.001},1e-6,0.125,2,false);
  (sums,norm,valid) = S.jacobianNorm({1,2},{1,2,1},{1,2,2},{-1,-3,2});
  (predicted,spacing,shorter) = S.decayGrid({1,0},{0.875,0},{-1,0},{-0.875,0},
    {0.001,0.001},1e-6,0.01,0.125,12,1,0.125,0.01,1e-12,{1,2},{1,2},{-1,-1});
  (edges,trial,fixedMargin) = S.quadraticGrid({1,0},{-1,0},{-0.875,0},
    {0.001,0.001},1e-6,0.01,0.125,12,1,0.01,0.125,{1,2},{1,2},{-1,-1});
  (isolated,coordinate,cap) = S.expansion({0,0},{1,2,1,2},{1,1,2,2},{-3,2,0.1,8});
  (overlapping,unresolved,uncapped) = S.expansion({0,0},{1,2,1,2},{1,1,2,2},{2,-3,3,-4});
  assert(h == 0.001 and rapid and change > 1, "The measured change resolves a decaying mode");
  assert(valid and norm == 5 and sums[2] == 3, "Use the scaled absolute row sums");
  assert(spacing == 0.125 and shorter == 0 and predicted[1] == -0.875, "Use the series on an exact chord");
  assert(trial == 0.125 and fixedMargin, "Use the full quadratic trial for a slow dissipative chord");
  assert(coordinate == 2 and cap == 0.0625, "Isolate the expanding coordinate");
  assert(unresolved == 0 and uncapped == 0, "A positive diagonal alone does not prove growth");
end BDFStartupTests;
