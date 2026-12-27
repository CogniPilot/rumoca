// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
model StageStorage "Shared storage for two layout families and up to one tile per lane"
  input Real samples[2,33] = fill(-1.0,2,33);
  output Real bytes[2,33];
equation
  bytes = fitTileStorage(samples);
end StageStorage;
