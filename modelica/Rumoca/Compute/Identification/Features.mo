// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
model Features "Share the same features between calibration and prediction"
  input Real shape[12] = zeros(12);
  input Real issueNs = 1;
  input Real memoryNs = 1;
  input Real dependencyNs = 1;
  input Real dispatchNs = 1;
  input Real projection[31,13] = zeros(31,13);
  input Real service[11] = zeros(11) "ChainGrid service descriptors, zero for non-map projections";
  output Real analytic[32];
  output Real hidden[32];
  output Real baseNs;
equation
  (analytic,hidden,baseNs) = basis(shape,issueNs,memoryNs,dependencyNs,dispatchNs,projection,service);
end Features;
