// SPDX-License-Identifier: Apache-2.0 AND MIT
// Arithmetic follows the fold-three reduction in NVIDIA Warp 1.20.1.
// Copyright (c) 2026 NVIDIA CORPORATION & AFFILIATES. All rights reserved.
// Copyright 2022 Richard Barnes, Peter Ahrens, James Demmel.
// Copyright 2026 CogniPilot Foundation.
// See the binned summation attribution in the repository NOTICE.
within Rumoca.Benchmarks.MuJoCo.Warp;
package BinnedSum "Warp run-to-run deterministic sum of Binary32 scatter contributions"
  import Rumoca.Benchmarks.MuJoCo.Warp.BinnedRounding;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function sum "Round a segment of independent Warp scatter contributions"
    input Real values[:];
    input Integer count = size(values, 1) "Length of the populated prefix";
    output Real total;
  protected
    Real primary[3], carries[3], nextPrimary[3], nextCarries[3];
    Integer bin, nextBin;
  algorithm
    assert(count >= 0 and count <= size(values, 1), "Invalid reduction prefix");
    primary := zeros(3);
    carries := zeros(3);
    bin := empty;
    for i in 1:size(values, 1) loop
      if i > count then
        break;
      end if;
      (nextPrimary, nextCarries, nextBin) := deposit(values[i]);
      (primary, carries, bin) := merge(primary, carries, bin, nextPrimary, nextCarries, nextBin);
    end for;
    total := decode(primary, carries, bin);
  end sum;

  function prepareBinary32 "Subtract Binary32 anchors and compute the carry units"
    input Real primary[3];
    input Integer exponentField(min = 0, max = 255) "Bits 23 through 30 of the first primary";
    output Real terms[6] "Three residues followed by three carry units";
  protected
    Integer index;
    Real first, middle, last;
  algorithm
    index := div(266 - exponentField, 13);
    first := if index <= 0 then 2.0^125 else carryUnit(min(index, lastBin));
    middle := if index == 0 then 2.0^124 elseif index >= lastBin then first else first*2.0^(-13);
    last := if index >= lastBin - 1 then middle else middle*2.0^(-13);
    // Each carry unit is one sixth of the corresponding Binary32 anchor.
    terms := {primary[1] - 6*first, primary[2] - 6*middle, primary[3] - 6*last,
              first, middle, last};
  end prepareBinary32;

  function reconstructBinary64 "Sum the Binary32 terms in Warp's Binary64 accumulation order"
    input Real primaryFirst, residues[3], carries[3], units[3];
    input Integer exponentField(min = 0, max = 255);
    output Real value;
  protected
    Real scale;
  algorithm
    if primaryFirst == 0 or exponentField == 255 then
      value := primaryFirst;
    else
      scale := if exponentField == 254 then 4096 else 1;
      // Binary32 carries and residues multiplied by these powers of two are
      // exact in Binary64, so the only rounding is at each ordered addition.
      value := fusedMultiplyAdd(carries[1], units[1]*scale, 0);
      value := fusedMultiplyAdd(carries[2], units[2], value);
      value := fusedMultiplyAdd(residues[1], scale, value);
      value := fusedMultiplyAdd(carries[3], units[3], value);
      value := value + residues[2];
      value := value + residues[3];
    end if;
  end reconstructBinary64;

  function depositSeedBinary32 "Choose the starting bins and scaled first contribution"
    input Real contribution;
    input Integer exponentField, fraction;
    output Real seed[6] "Carry units, correction multiplier, first argument, and unscaled contribution";
  protected
    Integer index;
    Real value;
  algorithm
    // The two lowest bins divide the subnormal range at 2^(-132).
    index := if exponentField == 0 then (if fraction >= 131072 then 19 else lastBin)
      elseif exponentField == 255 then lastBin else div(254 - exponentField, 13);
    value := if exponentField == 255 then 0 else contribution;
    seed := {clampedCarryUnit(index), clampedCarryUnit(index + 1), clampedCarryUnit(index + 2),
      if index == 0 then 2048 else 1,
      if index == 0 then value*compression else value, value};
  end depositSeedBinary32;

  function oddEncoding "Set the low significand bit of a Binary32 encoding"
    input Integer word(min = 0, max = 4294967295);
    output Integer result;
  algorithm
    result := word + (1 - mod(word, 2));
  end oddEncoding;

  function normalizeEncoding "Set the high significand digits of a Binary32 bin and return their carry"
    input Integer word(min = 0, max = 4294967295);
    output Integer normalized[2] "Normalized Binary32 encoding and signed carry delta";
  protected
    Integer digit;
  algorithm
    digit := mod(div(word, 2097152), 4);
    normalized := {word + (2 - digit)*2097152, digit - 2};
  end normalizeEncoding;

  function addCarryBinary32 "Add the signed significand carry in Binary32"
    input Real original;
    input Integer delta;
    output Real value = original + delta;
  end addCarryBinary32;

  function depositBinBinary32 "Add the odd contribution to one bin and propagate its residue"
    input Real remaining, roundedOdd, unit, multiplier;
    output Real bin[2] "Updated primary and remaining contribution";
  protected
    Real anchor, delta;
  algorithm
    anchor := 6*unit;
    bin[1] := roundedOdd + anchor;
    delta := (anchor - bin[1])*multiplier;
    bin[2] := remaining + delta;
    if multiplier > 1 then
      bin[2] := bin[2] + delta;
    end if;
  end depositBinBinary32;

  function finishDepositBinary32 "Finish the deposited primaries before encoding normalization"
    input Real contribution, primary[2], finalOdd, units[3];
    input Integer exponentField;
    output Real accumulator[7] "Primaries, carries, and a 0/1 encoding normalization flag";
  algorithm
    if exponentField == 255 then
      accumulator := {0 + contribution, 0, 0, 0, 0, 0, 0};
    else
      accumulator := {primary[1], primary[2], 6*units[3] + finalOdd, 0, 0, 0, 1};
    end if;
  end finishDepositBinary32;

  function mergeBinary32 "Align and combine two fold-three accumulators before encoding normalization"
    input Real left[6], right[6] "Primaries followed by carries";
    input Integer leftField, rightField "First-primary exponent fields";
    output Real accumulator[7] "Primaries, carries, and a 0/1 encoding normalization flag";
  protected
    Integer leftIndex, rightIndex, index, shift;
    Real base[6], aligned[6], unit;
  algorithm
    if right[1] == 0 then
      accumulator := cat(1, left, {0.0});
    elseif left[1] == 0 then
      accumulator := cat(1, right, {0.0});
    elseif leftField == 255 or rightField == 255 then
      accumulator := cat(1, left, {0.0});
      accumulator[1] := left[1] + right[1];
    else
      leftIndex := div(266 - leftField, 13);
      rightIndex := div(266 - rightField, 13);
      index := min(leftIndex, rightIndex);
      shift := abs(leftIndex - rightIndex);
      base := if leftIndex <= rightIndex then left else right;
      aligned := if leftIndex <= rightIndex then right else left;
      accumulator := cat(1, base, {1.0});
      for slot in 1:3 loop
        unit := clampedCarryUnit(index + slot - 1);
        if shift < slot then
          accumulator[slot] := base[slot] + (aligned[slot - shift] - 6*unit);
          accumulator[slot + 3] := base[slot + 3] + aligned[slot + 3 - shift];
        end if;
      end for;
    end if;
  end mergeBinary32;

  function alignedSeed "Derive successive fold-three units from the leading bin"
    input Real contribution;
    input Integer exponentField, fraction;
    output Real seed[6];
  protected
    Integer index;
    Real value, first, middle, last;
  algorithm
    index := if exponentField == 0 then (if fraction >= 131072 then 19 else lastBin)
      elseif exponentField == 255 then lastBin else div(254 - exponentField, 13);
    value := if exponentField == 255 then 0 else contribution;
    (first, middle, last) := consecutiveUnits(index);
    seed := {first, middle, last, if index == 0 then 2048 else 1,
      if index == 0 then value*compression else value, value};
  end alignedSeed;

  function alignedDeposit "Normalize each primary by one exact carry unit"
    input Real contribution, primary[2], finalOdd, units[3];
    input Integer exponentField;
    output Real accumulator[7];
  protected
    Real third;
    Boolean low1, low2, low3;
  algorithm
    if exponentField == 255 then
      accumulator := {0 + contribution, 0, 0, 0, 0, 0, 0};
    else
      // The anchor is 6u. A deposited primary lies in [5u, 7u).
      // Moving the high digit into the carry gives a primary in [6u, 7u).
      third := 6*units[3] + finalOdd;
      low1 := primary[1] < 6*units[1];
      low2 := primary[2] < 6*units[2];
      low3 := third < 6*units[3];
      accumulator := {if low1 then primary[1] + units[1] else primary[1],
                      if low2 then primary[2] + units[2] else primary[2],
                      if low3 then third + units[3] else third,
                      if low1 then -1 else 0, if low2 then -1 else 0, if low3 then -1 else 0, 0};
    end if;
  end alignedDeposit;

  function alignedMerge "Merge normalized fold-three bins at fixed offsets"
    input Real left[6], right[6];
    input Integer leftField, rightField;
    output Real accumulator[7];
  protected
    Integer leftIndex, rightIndex, shift;
    Real base[6], aligned[6], first, middle, last, a, b, c, ca, cb, cc;
    Boolean high1, high2, high3;
  algorithm
    if right[1] == 0 then
      accumulator := cat(1, left, {0.0});
    elseif left[1] == 0 then
      accumulator := cat(1, right, {0.0});
    elseif leftField == 255 or rightField == 255 then
      accumulator := cat(1, left, {0.0});
      accumulator[1] := left[1] + right[1];
    else
      leftIndex := div(266 - leftField, 13);
      rightIndex := div(266 - rightField, 13);
      shift := abs(leftIndex - rightIndex);
      base := if leftIndex <= rightIndex then left else right;
      aligned := if leftIndex <= rightIndex then right else left;
      (first, middle, last) := consecutiveUnits(min(leftIndex, rightIndex));
      // Subtract the anchor before adding to preserve the original rounding.
      a := if shift == 0 then base[1] + (aligned[1] - 6*first) else base[1];
      b := if shift < 2 then base[2] +
        ((if shift == 0 then aligned[2] else aligned[1]) - 6*middle) else base[2];
      c := if shift < 3 then base[3] +
        ((if shift == 0 then aligned[3] elseif shift == 1 then aligned[2] else aligned[1]) - 6*last)
        else base[3];
      ca := if shift == 0 then base[4] + aligned[4] else base[4];
      cb := if shift < 2 then base[5] + (if shift == 0 then aligned[5] else aligned[4]) else base[5];
      cc := if shift < 3 then base[6] +
        (if shift == 0 then aligned[6] elseif shift == 1 then aligned[5] else aligned[4])
        else base[6];
      // Two normalized residues sum to less than 2u, giving at most one carry.
      high1 := a >= 7*first;
      high2 := b >= 7*middle;
      high3 := c >= 7*last;
      accumulator := {if high1 then a - first else a,
                      if high2 then b - middle else b,
                      if high3 then c - last else c,
                      if high1 then ca + 1 else ca,
                      if high2 then cb + 1 else cb,
                      if high3 then cc + 1 else cc, 0};
    end if;
  end alignedMerge;

protected
  constant Integer lastBin = 20;
  constant Integer empty = lastBin + 1;
  constant Real maximum = 3.4028234663852886e38;
  constant Real compression = 1.0/4096;
  constant Real carryUnits = 2097152 "One carry in units of a reference bin's least significant bit";

  function carryUnit "Return the Binary32 carry unit for an uncompressed bin"
    input Integer index(min = 1, max = lastBin);
    output Real power;
  protected
    Integer group, remainder;
    Real high, low;
  algorithm
    // The factors and product are exact Binary32 powers of two.
    group := div(index - 1, 4);
    remainder := mod(index - 1, 4);
    high := if group == 0 then 2.0^124 elseif group == 1 then 2.0^72
      elseif group == 2 then 2.0^20 elseif group == 3 then 2.0^(-32) else 2.0^(-84);
    low := if remainder == 0 then 1 elseif remainder == 1 then 2.0^(-13)
      elseif remainder == 2 then 2.0^(-26) else 2.0^(-39);
    power := high*low;
  end carryUnit;

  function clampedCarryUnit "Return the carry unit using the nearest supported bin"
    input Integer index;
    output Real unit;
  algorithm
    unit := if index <= 0 then 2.0^125 else carryUnit(min(lastBin, index));
  end clampedCarryUnit;

  function consecutiveUnits "Handle the compressed leading bin and clamped subnormal tail"
    input Integer index;
    output Real first, middle, last;
  algorithm
    first := clampedCarryUnit(index);
    middle := if index == 0 then 2.0^124 elseif index >= lastBin then first else first*2.0^(-13);
    last := if index >= lastBin - 1 then middle else middle*2.0^(-13);
  end consecutiveUnits;

  function exponent "Exponent of a bin's reference significand of 1.5"
    input Integer index;
    output Integer power;
  algorithm
    power := if index == 0 then 127 else 139 - 13*min(index, lastBin);
  end exponent;

  function reference "Reference value of a bin"
    input Integer index;
    output Real anchor;
  algorithm
    anchor := 1.5*BinnedRounding.realPowers[exponent(index) + 150];
  end reference;

  function binOf "Locate the bin for the magnitude of a finite value"
    input Real magnitude;
    output Integer index;
  algorithm
    index := lastBin;
    for candidate in 0:lastBin - 1 loop
      if magnitude >= BinnedRounding.realPowers[265 - 13*candidate] then
        index := candidate;
        break;
      end if;
    end for;
  end binOf;

  function odd "Set the least significant Binary32 significand bit"
    input Real value;
    output Real rounded;
  protected
    Integer lower, upper, middle, significand;
    Real magnitude, ulp;
  algorithm
    magnitude := abs(value);
    lower := 1;
    upper := size(BinnedRounding.realPowers, 1);
    for probe in 1:9 loop
      middle := div(lower + upper + 1, 2);
      if magnitude >= BinnedRounding.realPowers[middle] then
        lower := middle;
      else
        upper := max(1, middle - 1);
      end if;
    end for;
    ulp := BinnedRounding.realPowers[max(1, lower - 23)];
    significand := integer(magnitude/ulp);
    if mod(significand, 2) == 0 then
      rounded := if value < 0 then value - ulp else value + ulp;
    else
      rounded := value;
    end if;
  end odd;

  function deposit "Initialize one scatter contribution in its own bin range"
    input Real value;
    output Real primary[3], carries[3];
    output Integer index;
  protected
    Real remaining, anchor, next, delta;
  algorithm
    if abs(value) > maximum or value <> value then
      primary := {value, 0, 0};
      carries := zeros(3);
      index := 0;
    else
      index := binOf(abs(value));
      remaining := value;
      primary := zeros(3);
      for slot in 1:3 loop
        anchor := reference(index + slot - 1);
        if slot == 1 and index == 0 then
          next := odd(remaining*compression) + anchor;
          delta := (anchor - next)*2048;
          remaining := remaining + delta;
          remaining := remaining + delta;
        else
          next := odd(remaining) + anchor;
          remaining := remaining + (anchor - next);
        end if;
        primary[slot] := next;
      end for;
      (primary, carries) := normalize(primary, zeros(3), index);
    end if;
  end deposit;

  function normalize "Move the high mantissa digits of each primary bin into its carry"
    input Real primary[3], carries[3];
    input Integer index;
    output Real nextPrimary[3], nextCarries[3];
  protected
    Real unit, carryDelta;
  algorithm
    for slot in 1:3 loop
      unit := BinnedRounding.realPowers[exponent(index + slot - 1) + 148];
      carryDelta := integer(primary[slot]/unit) - 6;
      nextCarries[slot] := carries[slot] + carryDelta;
      nextPrimary[slot] := primary[slot] - carryDelta*unit;
    end for;
  end normalize;

  function merge "Combine two deposited accumulators using aligned bin ranges"
    input Real leftPrimary[3], leftCarries[3];
    input Integer leftBin;
    input Real rightPrimary[3], rightCarries[3];
    input Integer rightBin;
    output Real primary[3], carries[3];
    output Integer index;
  protected
    Integer shift, source;
  algorithm
    if leftBin == empty then
      primary := rightPrimary;
      carries := rightCarries;
      index := rightBin;
    elseif abs(leftPrimary[1]) > maximum or leftPrimary[1] <> leftPrimary[1]
        or abs(rightPrimary[1]) > maximum or rightPrimary[1] <> rightPrimary[1] then
      primary := {leftPrimary[1] + rightPrimary[1], 0, 0};
      carries := zeros(3);
      index := 0;
    else
      index := min(leftBin, rightBin);
      shift := leftBin - rightBin;
      if shift > 0 then
        primary := rightPrimary;
        carries := rightCarries;
        for slot in 1:3 loop
          source := slot - shift;
          if source >= 1 then
            primary[slot] := primary[slot] + (leftPrimary[source] - reference(leftBin + source - 1));
            carries[slot] := carries[slot] + leftCarries[source];
          end if;
        end for;
      else
        primary := leftPrimary;
        carries := leftCarries;
        for slot in 1:3 loop
          source := slot + shift;
          if source >= 1 then
            primary[slot] := primary[slot] + (rightPrimary[source] - reference(rightBin + source - 1));
            carries[slot] := carries[slot] + rightCarries[source];
          end if;
        end for;
      end if;
      (primary, carries) := normalize(primary, carries, index);
    end if;
  end merge;

  function decode "Reproduce Warp's ordered Binary64 reconstruction and final rounding"
    input Real primary[3], carries[3];
    input Integer index;
    output Real total;
  protected
    Integer bottom, words[2], carry[3], residue[3], shifts[3], power;
  algorithm
    if index == empty or abs(primary[1]) > maximum or primary[1] <> primary[1] then
      total := primary[1];
      return;
    end if;
    bottom := exponent(index + 2) - 23;
    for slot in 1:3 loop
      power := exponent(index + slot - 1) - 23;
      shifts[slot] := power - bottom + (if index == 0 and slot == 1 then 12 else 0);
      carry[slot] := integer(carries[slot])*integer(carryUnits);
      residue[slot] := integer((primary[slot] - reference(index + slot - 1))/BinnedRounding.realPowers[power + 150]);
    end for;
    words := BinnedRounding.addDouble({0, 0}, carry[1], shifts[1]);
    words := BinnedRounding.addDouble(words, carry[2], shifts[2]);
    words := BinnedRounding.addDouble(words, residue[1], shifts[1]);
    words := BinnedRounding.addDouble(words, carry[3], shifts[3]);
    words := BinnedRounding.addDouble(words, residue[2], shifts[2]);
    words := BinnedRounding.addDouble(words, residue[3], shifts[3]);
    total := BinnedRounding.toSingle(words, bottom);
  end decode;

  annotation(Documentation(info = "<html>
<p>Replays the exponent bins used for Warp's run-to-run Binary32 atomic
add. Each scatter contribution is deposited on its own before the binned
accumulators are combined. The caller adds the rounded segment total to
the destination's initial value.</p>
</html>"));
end BinnedSum;
