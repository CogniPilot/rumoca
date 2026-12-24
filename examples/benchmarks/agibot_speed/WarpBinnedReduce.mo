// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

model WarpBinnedReduce "Binary32 owners used by the binned reduce-by-key fixture"
  import Rumoca.Benchmarks.MuJoCo.Warp.BinnedSum;

  input Real contribution = 0, remaining = 0, oddValue = 0, unit = 0, multiplier = 1;
  input Real primary[2] = zeros(2), units[3] = zeros(3);
  input Real left[6] = zeros(6), right[6] = zeros(6);
  input Integer exponentField = 0, fraction = 0, leftField = 0, rightField = 0;
  input Real originalCarry = 0;
  input Integer carryDelta = 0;
  output Real seed[6] = BinnedSum.depositSeedBinary32(contribution, exponentField, fraction);
  output Real lane[2] = BinnedSum.depositBinBinary32(remaining, oddValue, unit, multiplier);
  output Real deposit[7] = BinnedSum.finishDepositBinary32(contribution, primary, oddValue, units, exponentField);
  output Real merged[7] = BinnedSum.mergeBinary32(left, right, leftField, rightField);
  output Real carried = BinnedSum.addCarryBinary32(originalCarry, carryDelta);
end WarpBinnedReduce;
