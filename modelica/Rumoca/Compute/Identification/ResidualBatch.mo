// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
model ResidualBatch "Compare residual bases at a fixed coefficient budget"
  input Real analytic[32] = zeros(32);
  input Real hidden[32] = zeros(32);
  output Real localTerms[32];
  output Real expertTerms[32];
equation
  (localTerms,expertTerms) = residualFeatures(analytic,hidden);
end ResidualBatch;
