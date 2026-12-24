// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

model RadixSortParity "Stable ascending permutation of signed 64-bit scatter keys"
  function digit
    input Integer shiftedWord(min = 0, max = 4294967295);
    input Integer mask(min = 0, max = 4294967295) "One less than the digit radix";
    output Integer value;
  algorithm
    value := mod(shiftedWord, mask + 1);
  end digit;

  function stablePermutation
    input Integer keys[:];
    output Integer order[size(keys, 1)];
  protected
    constant Integer scales[8] = {1, 256, 65536, 16777216, 4294967296,
        1099511627776, 281474976710656, 72057594037927936};
    Integer counts[256], starts[256], nextOrder[size(keys, 1)];
    Integer bins[size(keys, 1)], quotient, shiftedWord, bin, base, write;
  algorithm
    order := 1:size(keys, 1);
    nextOrder := order;
    for pass in 1:8 loop
      counts := fill(0, 256);
      for row in 1:size(keys, 1) loop
        quotient := div(keys[order[row]] - mod(keys[order[row]], scales[pass]), scales[pass]);
        shiftedWord := mod(quotient + (if pass == 8 then 128 else 0), 4294967296);
        bin := digit(shiftedWord, 255) + 1;
        bins[row] := bin;
        counts[bin] := counts[bin] + 1;
      end for;
      base := 1;
      for binIndex in 1:256 loop
        starts[binIndex] := base;
        base := base + counts[binIndex];
      end for;
      for row in 1:size(keys, 1) loop
        bin := bins[row];
        write := starts[bin];
        nextOrder[write] := order[row];
        starts[bin] := write + 1;
      end for;
      order := nextOrder;
    end for;
  end stablePermutation;

  final parameter Integer count = 16;
  input Integer keys[count] = fill(0, count);
  input Integer shiftedWord = 0, mask = 0;
  output Integer order[count](each start = 1);
  output Integer bucket(start = 0);
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    order = stablePermutation(sample(keys));
    bucket = digit(sample(shiftedWord), sample(mask));
  end when;
end RadixSortParity;
