// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
model PredictStep "Evaluate a fitted predictor"
  input Real x[32] = zeros(32);
  input Real weights[32] = zeros(32);
  input Real baseNs = 1;
  output Real estimate;
equation
  estimate = predict(x, weights, baseNs);
end PredictStep;
