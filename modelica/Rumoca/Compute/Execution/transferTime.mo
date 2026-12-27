// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Execution;
function transferTime "Time to make one buffer available on the receiver"
  input Real bytes;
  input Real setupNs;
  input Real bytesPerNs;
  output Real ns;
algorithm
  ns := if bytes > 0 then setupNs + bytes/bytesPerNs else 0;
end transferTime;
