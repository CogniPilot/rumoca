// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
function predict "Positive runtime estimate in ns with an optional analytical baseline"
  input Real x[:];
  input Real weights[size(x,1)];
  input Real baseNs;
  output Real estimate;
algorithm
  estimate := baseNs * exp(weights*x);
end predict;
