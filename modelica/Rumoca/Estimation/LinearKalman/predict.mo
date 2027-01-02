within Rumoca.Estimation.LinearKalman;
function predict "Propagate the estimate one step: x := F*x, P := F*P*F' + Q"
  input Real F[:, size(F, 1)] "State transition matrix";
  input Real Q[size(F, 1), size(F, 1)] "Process noise covariance";
  input Real x[size(F, 1)] "Estimate";
  input Real P[size(F, 1), size(F, 1)] "Estimate covariance";
  output Real xPredicted[size(F, 1)] "Predicted estimate";
  output Real PPredicted[size(F, 1), size(F, 1)] "Predicted covariance";
algorithm
  xPredicted := F * x;
  PPredicted := LinearAlgebra.symmetrize(LinearAlgebra.transformCovariance(F, P) + Q);
  annotation(Documentation(info="<html>
<p>Use square matrices of state dimension and a process covariance for one step. For a scalar
state with transition 0.5, variance 4 and process variance 1, the predicted variance is 2. The
transition can contract uncertainty even as process noise adds to it.</p>
</html>"));
end predict;
