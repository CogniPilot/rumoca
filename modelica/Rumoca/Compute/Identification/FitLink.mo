// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
model FitLink "Fit one direction using medians at two training sizes"
  input Real smallBytes = 8, largeBytes = 16777216;
  input Real smallNs = 1, largeNs = 2;
  output Real setupNs, bytesPerNs;
equation
  (setupNs,bytesPerNs) = fitTransferLink(smallBytes,largeBytes,smallNs,largeNs);
  annotation(Documentation(info="<html>
<p>Measure small and large transfers in one direction with the same synchronization policy.
Replace the default times with medians in ns before using the fitted setup cost and transfer
rate in <a href=\"modelica://Rumoca.Compute.Hardware.HostLink\">HostLink</a>.</p>
</html>"));
end FitLink;
