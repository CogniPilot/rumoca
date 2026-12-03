within Rumoca.MathUtilities;
function norm "Euclidean norm of a vector"
  input Real value[:];
  output Real result;
algorithm
  result := sqrt(value * value);
  annotation(Inline = true);
end norm;
