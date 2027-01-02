// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
function predict "Positive runtime estimate in ns with an optional analytical baseline"
  input Real x[:];
  input Real weights[size(x,1)];
  input Real baseNs;
  output Real estimate;
algorithm
  estimate := baseNs * exp(weights*x);
  annotation(Documentation(info="<html>
<p>Multiply a positive baseline in nanoseconds by the exponential of the feature and weight
dot product. Zero weights reproduce the baseline. For one feature of 1 and weight log(2), a 10
ns baseline gives 20 ns.</p>
</html>"));
end predict;
