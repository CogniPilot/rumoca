// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
function banditRadius "Linear bandit exploration radius before scaling"
  input Real features[:];
  input Real covariance[size(features,1),size(features,1)] "Inverse regularized Gram matrix";
  output Real radius;
algorithm
  // Li et al. (2010), LinUCB. For a cost, subtract the scaled radius.
  radius := sqrt(max(0,features*(covariance*features)));
  annotation(Documentation(info="<html>
<p>For n features, provide the n by n inverse regularized Gram matrix in the same feature
order. With the identity matrix and features <code>{3,4}</code>, the unscaled radius is 5.
Subtract the scaled radius when minimizing an estimated cost.</p>
</html>"));
end banditRadius;
