// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Warp;
package BinnedRounding "Rounding the final dyadic sum for the Warp reduction"
  constant Real realPowers[277] = {2.0^(i - 150) for i in 1:277}
    "Exactly represented Binary32 powers from 2^-149 through 2^127";

  function addDouble "Add a dyadic term and round the resulting sum to Binary64"
    input Integer words[2] "Signed high word and unsigned low word";
    input Integer coefficient "Signed term in units of 2^shift low words";
    input Integer shift(min = 0, max = 26);
    output Integer rounded[2];
  protected
    Integer stride, low, bits, drop, significand;
    Integer absoluteWords[2];
  algorithm
    stride := wordPowers[33 - shift];
    low := words[2] + mod(coefficient, stride)*wordPowers[shift + 1];
    rounded := {words[1] + div(coefficient - mod(coefficient, stride), stride) + div(low, radix), mod(low, radix)};
    absoluteWords := if rounded[1] < 0 then negate(rounded) else rounded;
    bits := wordLength(absoluteWords[1]);
    if bits > 21 then
      drop := bits - 21;
      significand := roundMagnitude(absoluteWords[2], drop, false);
      low := significand*wordPowers[drop + 1];
      absoluteWords := {absoluteWords[1] + div(low, radix), mod(low, radix)};
      rounded := if rounded[1] < 0 then negate(absoluteWords) else absoluteWords;
    end if;
  end addDouble;

  function toSingle "Convert the signed dyadic accumulator to Binary32"
    input Integer words[2];
    input Integer lowExponent "Base-two exponent of one low-word unit";
    output Real total;
  protected
    Integer absoluteWords[2], bits, drop, significand, exponent;
    Real magnitude;
  algorithm
    absoluteWords := if words[1] < 0 then negate(words) else words;
    bits := if absoluteWords[1] == 0 then wordLength(absoluteWords[2]) else 32 + wordLength(absoluteWords[1]);
    drop := max(0, max(bits - 24, -149 - lowExponent));
    if drop > 32 then
      significand := roundMagnitude(absoluteWords[1], drop - 32, absoluteWords[2] <> 0);
    elseif drop == 32 then
      significand := absoluteWords[1];
      if absoluteWords[2] > div(radix, 2) or
          (absoluteWords[2] == div(radix, 2) and mod(significand, 2) <> 0) then
        significand := significand + 1;
      end if;
    else
      significand := absoluteWords[1]*wordPowers[33 - drop] + roundMagnitude(absoluteWords[2], drop, false);
    end if;
    exponent := lowExponent + drop;
    magnitude := if exponent <= 127 then significand*realPowers[exponent + 150]
      else (significand*realPowers[277])*realPowers[exponent - 127 + 150];
    total := if words[1] < 0 then -magnitude else magnitude;
  end toSingle;

protected
  constant Integer radix = 4294967296;
  constant Integer wordPowers[54] = {integer(2.0^(i - 1)) for i in 1:54};

  function negate "Negate a signed pair while keeping the low word nonnegative"
    input Integer words[2];
    output Integer opposite[2];
  algorithm
    opposite := if words[2] == 0 then {-words[1], 0} else {-words[1] - 1, radix - words[2]};
  end negate;

  function wordLength "Count the significant bits in a nonnegative word"
    input Integer word;
    output Integer bits;
  protected
    Integer low, high, middle;
  algorithm
    low := 0;
    high := size(wordPowers, 1) - 1;
    for probe in 1:6 loop
      middle := div(low + high + 1, 2);
      if word >= wordPowers[middle + 1] then
        low := middle;
      else
        high := max(0, middle - 1);
      end if;
    end for;
    bits := if word == 0 then 0 else low + 1;
  end wordLength;

  function roundMagnitude "Discard low bits with round-to-nearest, ties-to-even"
    input Integer magnitude;
    input Integer drop;
    input Boolean sticky "A lower word contributes additional nonzero bits";
    output Integer rounded;
  protected
    Integer unit, half, remainder;
  algorithm
    unit := wordPowers[drop + 1];
    rounded := div(magnitude, unit);
    if drop > 0 then
      remainder := mod(magnitude, unit);
      half := div(unit, 2);
      if remainder > half or (remainder == half and (sticky or mod(rounded, 2) <> 0)) then
        rounded := rounded + 1;
      end if;
    end if;
  end roundMagnitude;
  annotation(Documentation(info="<html>
<p>The reduction stores a signed high word and an unsigned low word in base 2³².
<a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Warp.BinnedRounding.addDouble\">addDouble</a>
adds an integer coefficient shifted by 0 to 26 bits.
<a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Warp.BinnedRounding.toSingle\">toSingle</a>
takes the exponent of one low-word unit.</p>
<p>For example, words <code>{0,3}</code> and exponent −1 represent 3 × 2⁻¹ = 1.5. This
representation requires an integer range large enough for the radix 4294967296.</p>
</html>"));
end BinnedRounding;
