// SPDX-License-Identifier: Apache-2.0 AND MIT
// Arithmetic follows the fold-three reduction in NVIDIA Warp 1.20.1.
// Copyright (c) 2026 NVIDIA CORPORATION & AFFILIATES. All rights reserved.
// Copyright 2022 Richard Barnes, Peter Ahrens, James Demmel.
// See the binned summation attribution in the repository NOTICE.
within Rumoca.Benchmarks.MuJoCo.Warp;
package BinnedSum "Warp run-to-run deterministic sum of Binary32 scatter contributions"
  import Rumoca.Benchmarks.MuJoCo.Warp.BinnedRounding;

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

protected
  constant Integer lastBin = 20;
  constant Integer empty = lastBin + 1;
  constant Real maximum = 3.4028234663852886e38;
  constant Real compression = 1.0/4096;
  constant Real carryUnits = 2097152 "One carry in units of a reference bin's least significant bit";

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
