// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
function relativeTargets "Center alternative deployments of one workload for relative regression"
  input Real features[:,:] "One row per legal implementation";
  input Real measuredNs[size(features,1)] "Median time of each implementation";
  input Real baseNs[size(features,1)] "Positive reference, or all ones";
  output Real comparison[size(features,1),size(features,2)];
  output Real ratios[size(features,1)] "Geometric mean one";
protected
  Real sums[size(features,2)];
  Real total;
  Real logRatio[size(features,1)];
algorithm
  sums := zeros(size(features,2));
  total := 0;
  for i in 1:size(features,1) loop
    logRatio[i] := log(measuredNs[i]/baseNs[i]);
    total := total+logRatio[i];
    for j in 1:size(features,2) loop
      sums[j] := sums[j]+features[i,j];
    end for;
  end for;
  // The centered sum of squared errors equals the sum over unordered
  // pairs divided by the number of candidates. The offset is unobservable.
  for i in 1:size(features,1) loop
    ratios[i] := exp(logRatio[i]-total/size(features,1));
    for j in 1:size(features,2) loop
      comparison[i,j] := features[i,j]-sums[j]/size(features,1);
    end for;
  end for;
end relativeTargets;
