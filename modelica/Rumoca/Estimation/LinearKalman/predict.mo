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
end predict;
