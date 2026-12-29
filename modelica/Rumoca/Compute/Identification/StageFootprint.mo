// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
model StageFootprint "Matched compiled work and measured-stage estimate"
  input Real work[8] = ones(8);
  input Real origin[8] = ones(8);
  input Real layout[6] = ones(6);
  input Real reference[6] = ones(6);
  input Real measuredNs = 1;
  input Real fixedNs = 0;
  input Boolean comparable = false;
  output Real priorNs;
  output Real residual[32];
  output Boolean probe;
equation
  (priorNs,residual,probe) = transferStageFootprint(work,origin,layout,reference,measuredNs,fixedNs,comparable);
end StageFootprint;
