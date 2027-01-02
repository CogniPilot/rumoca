within Rumoca.Tests.Assertions;
function isFiniteMatrix "True when every matrix entry is finite"
  input Real values[:, :];
  output Boolean result;
algorithm
  result := true;
  for row in 1:size(values, 1) loop
    for column in 1:size(values, 2) loop
      result := result and values[row, column] == values[row, column]
        and abs(values[row, column]) < Estimation.StrapdownINS.ESKF.FiniteMagnitudeLimit;
    end for;
  end for;
  annotation(Documentation(info="<html>
<p>Apply the estimator’s strict magnitude bound to every matrix entry. A NaN fails the
self-comparison. Even a finite entry can fail if its absolute value reaches the bound.</p>
</html>"));
end isFiniteMatrix;
