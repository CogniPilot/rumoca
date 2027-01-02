within Rumoca.Tests.Assertions;
function isFiniteVector "True when every vector entry is finite"
  input Real values[:];
  output Boolean result;
algorithm
  result := true;
  for i in 1:size(values, 1) loop
    result := result and values[i] == values[i] and abs(values[i]) < Estimation.StrapdownINS.ESKF.FiniteMagnitudeLimit;
  end for;
  annotation(Documentation(info="<html>
<p>Each value must compare equal to itself and have magnitude strictly below the estimator’s
finite magnitude limit. A finite value at the limit also fails the check.</p>
</html>"));
end isFiniteVector;
