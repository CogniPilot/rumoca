// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
model PredictStep "Evaluate a fitted predictor"
  input Real x[32] = zeros(32);
  input Real weights[32] = zeros(32);
  input Real baseNs = 1;
  output Real estimate;
equation
  estimate = predict(x, weights, baseNs);
  annotation(Documentation(info="<html>
<p>Use the same 32 features and baseline convention as in
<a href=\"modelica://Rumoca.Compute.Identification.FitStep\">FitStep</a>. The estimate is in
nanoseconds. Compare it against a held-out duration to assess prediction error.</p>
</html>"));
end PredictStep;
