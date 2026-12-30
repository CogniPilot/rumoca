// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
model WorkloadFeatures "Predict elapsed time for different sizes of one fixed workload"
  input Real count = 1;
  input Real smallCount = 1, largeCount = 2;
  input Real smallNs = 1, largeNs = 2;
  input Real projection[31,13] = zeros(31,13);
  output Real analytic[32];
  output Real hidden[32];
  output Real baseNs;
equation
  (analytic, hidden, baseNs) = workloadBasis(count, smallCount, largeCount, smallNs,
    largeNs, projection);
end WorkloadFeatures;
