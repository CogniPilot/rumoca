// SPDX-License-Identifier: Apache-2.0
// Blocked arithmetic follows MuJoCo Warp 4.1.0, block_cholesky.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089NewtonCooperativeSearch "Binary32 operations of the blocked Newton search"
  import Stages = Rumoca.Benchmarks.MuJoCo.Warp.NewtonStages;

  input Real pivot = 1, diagonal = 1, entry = 0, scale = 1, first = 0, second = 0;
  input Real a[16] = zeros(16), b[16] = zeros(16), base = 0;
  input Real gradient[64] = zeros(64), solution[64] = zeros(64);
  input Integer lane(min=1, max=32) = 1;
  output Real pivots[2], inverse[1], scaled, updated, product, laneTerms[2];
  output Real accumulated[1], difference[1];
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    pivots = Stages.factorPivot(sample(pivot));
    inverse = Stages.inverseDiagonal(sample(diagonal));
    scaled = Stages.scaleEntry({sample(entry), sample(scale)});
    updated = Stages.eliminateEntry({sample(entry), sample(first), sample(second)});
    accumulated = Stages.accumulateProduct(sample(first), sample(second), sample(entry));
    difference = Stages.subtractSum(sample(base), sample(entry));
    product = Agibot089NewtonTileProducts.subtractProduct(sample(a), sample(b), sample(base));
    laneTerms = Agibot089NewtonTileProducts.searchLaneTerms(sample(gradient), sample(solution), sample(lane));
  end when;
end Agibot089NewtonCooperativeSearch;
