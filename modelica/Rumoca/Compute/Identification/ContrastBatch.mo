// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
model ContrastBatch "Relative cost targets for a candidate set"
  constant Integer layouts = 11;
  constant Integer terms = 32;
  input Real features[layouts,terms] = zeros(layouts,terms);
  input Real measuredNs[layouts] = ones(layouts);
  input Real baseNs[layouts] = ones(layouts);
  output Real comparison[layouts,terms];
  output Real ratios[layouts];
equation
  (comparison,ratios) = relativeTargets(features,measuredNs,baseNs);
end ContrastBatch;
