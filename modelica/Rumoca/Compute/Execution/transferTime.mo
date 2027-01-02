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
  annotation(Documentation(info="<html>
<p>Supply a positive sustained rate in bytes per nanosecond. An empty transfer skips setup.
For 100 bytes at 10 bytes/ns with 5 ns of setup, <code>transferTime(100,5,10)</code> returns
15 ns.</p>
</html>"));
end transferTime;
