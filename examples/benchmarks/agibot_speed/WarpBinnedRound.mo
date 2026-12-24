// SPDX-License-Identifier: Apache-2.0
model WarpBinnedRound "Binary64 reconstruction of a completed Warp Binary32 scatter reduction"
  import Rumoca.Benchmarks.MuJoCo.Warp.BinnedSum;

  input Real primaryFirst = 0, residues[3] = zeros(3), carries[3] = zeros(3), units[3] = zeros(3);
  input Integer exponentField = 0;
  output Real value = BinnedSum.reconstructBinary64(primaryFirst, residues, carries, units, exponentField);
end WarpBinnedRound;
