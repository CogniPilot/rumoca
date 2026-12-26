within Rumoca.FFT;
function radixTwo "Unscaled complex transform with radix-2 butterflies and reusable roots"
  input Real sourceR[:] "Real samples of a power-of-two length";
  input Real sourceI[size(sourceR, 1)] "Imaginary samples";
  input Real cosine[size(sourceR, 1)] "Real parts of the roots";
  input Real sine[size(sourceR, 1)] "Imaginary parts of the roots";
  input Integer order[size(sourceR, 1)] "Bit-reversed indices from bitReversedIndex";
  input Boolean separateOppositeRoot = true "Evaluate each output with its own table root";
  output Real a[size(sourceR, 1)] "Real parts in frequency order";
  output Real b[size(sourceR, 1)] "Imaginary parts in frequency order";
protected
  Integer n = size(sourceR, 1);
  Real lowerReal, lowerImaginary, upperReal, upperImaginary;
  Real turnedReal, turnedImaginary;
  Real phaseCosine, phaseSine, oppositeCosine, oppositeSine;
  Integer halfSpan, span, stride, lower, upper, phase, oppositePhase;
algorithm
  a := {sourceR[order[j]] for j in 1:n};
  b := {sourceI[order[j]] for j in 1:n};
  halfSpan := 1;
  while halfSpan < n loop
    span := 2*halfSpan;
    stride := div(n, span);
    for offset in 0:halfSpan - 1 loop
      phase := 1 + offset*stride;
      oppositePhase := phase + halfSpan*stride;
      phaseCosine := cosine[phase];
      phaseSine := sine[phase];
      oppositeCosine := cosine[oppositePhase];
      oppositeSine := sine[oppositePhase];
      for group in 0:stride - 1 loop
        lower := 1 + span*group + offset;
        upper := lower + halfSpan;
        lowerReal := a[lower];
        lowerImaginary := b[lower];
        upperReal := a[upper];
        upperImaginary := b[upper];
        if separateOppositeRoot then
          a[lower] := lowerReal + upperReal*phaseCosine - upperImaginary*phaseSine;
          b[lower] := lowerImaginary + upperReal*phaseSine + upperImaginary*phaseCosine;
          a[upper] := lowerReal + upperReal*oppositeCosine - upperImaginary*oppositeSine;
          b[upper] := lowerImaginary + upperReal*oppositeSine + upperImaginary*oppositeCosine;
        else
          turnedReal := phaseCosine*upperReal - phaseSine*upperImaginary;
          turnedImaginary := phaseSine*upperReal + phaseCosine*upperImaginary;
          a[upper] := lowerReal - turnedReal;
          b[upper] := lowerImaginary - turnedImaginary;
          a[lower] := lowerReal + turnedReal;
          b[lower] := lowerImaginary + turnedImaginary;
        end if;
      end for;
    end for;
    halfSpan := span;
  end while;
  annotation(Documentation(info = "<html>
<p>The root table selects the direction. Use exp(-2&pi;i k/n) for the
forward transform and exp(2&pi;i k/n) for the inverse.
Divide the inverse result by the transform length for a round trip.
The supplied roots for both butterfly outputs are evaluated in their
stated arithmetic order, which lets callers reproduce an established
transform's floating-point results. Set <code>separateOppositeRoot</code>
to false to rotate the upper input once and use its sum and difference
for the two outputs.</p>
</html>"));
end radixTwo;
