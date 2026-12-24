// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

model WarpBinnedEncoding "Export Binary32 significand operations over raw encodings"
  import Rumoca.Benchmarks.MuJoCo.Warp.BinnedSum;
  input Integer word = 0;
  output Integer odd(start = 0);
  output Integer normalized[2](start = {0, 0});
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    odd = BinnedSum.oddEncoding(sample(word));
    normalized = BinnedSum.normalizeEncoding(sample(word));
  end when;
end WarpBinnedEncoding;
