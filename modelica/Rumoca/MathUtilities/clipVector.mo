within Rumoca.MathUtilities;
function clipVector "Clamp every element of a vector to a closed interval"
  input Real value[:];
  input Real lower;
  input Real upper;
  output Real result[size(value, 1)];
algorithm
  for index in 1:size(value, 1) loop
    result[index] := MathUtilities.clip(value[index], lower, upper);
  end for;
  annotation(Inline = true,
    Documentation(info="<html>
<p>Every component uses the same lower and upper bounds. Clipping {3,4} to [-2,2] gives
{2,2}, whose length exceeds 2. To keep the direction and constrain the total magnitude
use <a href=\"modelica://Rumoca.MathUtilities.limitNorm\">limitNorm</a>.</p>
</html>"));
end clipVector;
