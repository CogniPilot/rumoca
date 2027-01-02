within Rumoca.Estimation.LinearKalman;
function update "Correct the estimate with a measurement z = H*x + v, Cov(v) = R"
  input Real H[:, :] "Measurement matrix";
  input Real R[size(H, 1), size(H, 1)] "Measurement noise covariance";
  input Real z[size(H, 1)] "Measurement";
  input Real x[size(H, 2)] "Predicted estimate";
  input Real P[size(H, 2), size(H, 2)] "Predicted covariance";
  output Real xUpdated[size(H, 2)] "Corrected estimate";
  output Real PUpdated[size(H, 2), size(H, 2)] "Corrected covariance";
  output Boolean accepted
    "False when H*P*H' + R is not numerically positive definite; the estimate is then returned unchanged";
protected
  Real innovationCovariance[size(H, 1), size(H, 1)];
  Real gainTransposed[size(H, 1), size(H, 2)] "S^-1*H*P, the transpose of the gain P*H'*S^-1";
  Real gain[size(H, 2), size(H, 1)];
algorithm
  innovationCovariance := LinearAlgebra.symmetrize(LinearAlgebra.transformCovariance(H, P) + R);
  (gainTransposed, accepted) := LinearAlgebra.solveSPD(innovationCovariance, H * P);
  if accepted then
    gain := transpose(gainTransposed);
    xUpdated := x + gain * (z - H * x);
    // Joseph form: stays symmetric positive semidefinite under rounding.
    PUpdated := LinearAlgebra.symmetrize(
      LinearAlgebra.josephUpdate(identity(size(H, 2)) - gain * H, P, gain, R));
  else
    xUpdated := x;
    PUpdated := P;
  end if;
  annotation(Documentation(info="<html>
<p>For n states and m observations use an m by n observation matrix and an m by m noise
covariance. With a direct scalar measurement of 3, prior mean 1 and both variances equal to 2,
the updated mean is 2 and variance 1. Check <code>accepted</code> before using the correction.
If the positive-definite solve fails the prior passes through unchanged.</p>
</html>"));
end update;
