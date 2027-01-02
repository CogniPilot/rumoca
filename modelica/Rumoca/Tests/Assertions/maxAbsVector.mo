within Rumoca.Tests.Assertions;
function maxAbsVector "Maximum absolute element of a vector"
  input Real values[:];
  output Real result;
algorithm
  result := 0.0;
  for i in 1:size(values, 1) loop
    result := max(result, abs(values[i]));
  end for;
  annotation(Documentation(info="<html>
<p>Use this to bound every component of an error vector at once. For {−3,2} the result is 3.
An empty vector gives zero.</p>
</html>"));
end maxAbsVector;
