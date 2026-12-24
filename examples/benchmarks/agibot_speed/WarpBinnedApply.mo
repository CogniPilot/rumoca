// SPDX-License-Identifier: Apache-2.0
model WarpBinnedApply "Final publication of a completed Warp Binary32 scatter reduction"
  import Rumoca.Benchmarks.MuJoCo.Warp.BinnedSum;

  function publish
    input Real destination, contribution;
    output Real value;
  algorithm
    value := destination + contribution;
  end publish;

  input Real destination = 0, contribution = 0;
  input Real primary[3] = zeros(3);
  input Integer exponentField = 0;
  output Real value = publish(destination, contribution);
  output Real terms[6] = BinnedSum.prepareBinary32(primary, exponentField);
end WarpBinnedApply;
