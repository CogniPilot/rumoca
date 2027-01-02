within Rumoca.MathUtilities;
function lowPass3 "Apply a first-order sample blend to a 3-vector"
  input Real sample[3];
  input Real previous[3];
  input Real sampleWeight;
  output Real result[3];
algorithm
  result := sampleWeight * sample + (1.0 - sampleWeight) * previous;
  annotation(Inline = true,
    Documentation(info="<html>
<p>Use the same coordinates and units for both vectors. One dimensionless weight blends
all three components as in
<a href=\"modelica://Rumoca.MathUtilities.lowPass\">lowPass</a>. Retain the returned
vector to use as <code>previous</code> at the next sample.</p>
</html>"));
end lowPass3;
