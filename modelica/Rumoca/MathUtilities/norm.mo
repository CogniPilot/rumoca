within Rumoca.MathUtilities;
function norm "Euclidean norm of a vector"
  input Real value[:];
  output Real result;
algorithm
  result := sqrt(value * value);
  annotation(Inline = true,
    Documentation(info="<html>
<p>The result is the square root of the vector's dot product with itself. Use components
with the same physical units. For example, velocities of {3,4} m/s give a speed of 5
m/s.</p>
</html>"));
end norm;
