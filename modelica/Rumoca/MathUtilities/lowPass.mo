within Rumoca.MathUtilities;
function lowPass "Apply a scalar first-order sample blend"
  input Real sample;
  input Real previous;
  input Real sampleWeight;
  output Real result;
algorithm
  result := sampleWeight * sample + (1.0 - sampleWeight) * previous;
  annotation(Inline = true,
    Documentation(info="<html>
<p>Give the current sample first and the previous output second. A weight of 0 retains
the previous value and 1 takes the entire sample. The function does not clamp the
weight. For a sample of 10 and a previous output of 2, a weight of 0.25 gives 4.</p>
</html>"));
end lowPass;
