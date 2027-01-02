// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
function initialize "Generate a fixed neural projection and an inverse ridge prior once per fit"
  input Real penalty(min=1e-12) "Positive L2 penalty for log-duration regression";
  output Real projection[31,13] "Bias and twelve slopes per hidden unit";
  output Real covariance[32,32] "Initial covariance for observe";
protected
  Real state;
algorithm
  // Huang, Zhu and Siew (2006). Integer products in this multiplicative
  // congruential generator are exactly representable in binary64.
  state := 173;
  for i in 1:31 loop
    for j in 1:13 loop
      state := 48271*state;
      state := state-2147483647*floor(state/2147483647);
      projection[i,j] := 2*state/2147483647-1;
    end for;
  end for;
  covariance := identity(32)/penalty;
  annotation(Documentation(info="<html>
<p>Choose a positive ridge penalty. The 31 by 13 projection repeats for a new fit, with a bias
and twelve slopes in each row. The initial 32 by 32 covariance is diagonal with entries equal
to the reciprocal penalty.</p>
</html>"));
end initialize;
