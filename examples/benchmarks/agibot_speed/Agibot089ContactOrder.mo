// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation
// Float32 contact ordering from MuJoCo Warp 4.1.0 sort.py, Copyright 2025 The Newton Developers.
model Agibot089ContactOrder "Total order on contact values including NaN payloads and signed zero"
  import Rumoca.Benchmarks.MuJoCo.Warp.ContactRows;

  input Integer word = 0;
  output Integer key;
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    key = ContactRows.floatWordKey(sample(word));
  end when;
end Agibot089ContactOrder;
