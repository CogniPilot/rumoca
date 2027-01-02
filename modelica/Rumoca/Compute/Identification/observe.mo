// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
function observe "One recursive least-squares observation, no forgetting"
  input Real x[:] "Basis values for the observation";
  input Real measuredNs "Median positive duration in nanoseconds";
  input Real baseNs "Mechanistic prediction or constant reference for direct regression";
  input Real prior[size(x,1)] "Current fitted coefficients";
  input Real covariance[size(x,1),size(x,1)] "Initially inverse ridge penalty times identity";
  output Real fitted[size(x,1)];
  output Real posterior[size(x,1),size(x,1)];
  output Boolean accepted "Invalid data leave the fitted state untouched";
protected
  Real v[size(x,1)];
  Real innovation;
  Real denominator;
algorithm
  v := covariance*x;
  denominator := 1+x*v;
  accepted := denominator >= 1 and measuredNs > 0 and baseNs > 0;
  innovation := if accepted then (log(measuredNs/baseNs)-prior*x)/denominator else 0;
  fitted := if accepted then prior+v*innovation else prior;
  for i in 1:size(x,1) loop
    for j in 1:size(x,1) loop
      posterior[i,j] := if accepted then covariance[i,j] - v[i]*v[j]/denominator
        else covariance[i,j];
    end for;
  end for;
  annotation(Documentation(info="<html>
<p>The fit learns the log ratio of measured to baseline duration. Use the same positive time
units for both. Carry forward the returned coefficients and covariance. If either duration is
nonpositive or the update denominator falls below one, the function returns the prior state
and clears the acceptance flag.</p>
</html>"));
end observe;
