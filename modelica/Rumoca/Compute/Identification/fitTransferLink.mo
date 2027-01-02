// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
function fitTransferLink "Fit fixed completion cost and sustained transfer rate using two measured anchors"
  input Real smallBytes, largeBytes, smallNs, largeNs;
  output Real setupNs, bytesPerNs;
algorithm
  bytesPerNs := (largeBytes-smallBytes)/(largeNs-smallNs);
  setupNs := max(0,smallNs-smallBytes/bytesPerNs);
  annotation(Documentation(info="<html>
<p>Supply two increasing byte counts and their increasing transfer times in ns. For 100 bytes
in 15 ns and 200 bytes in 25 ns, the slope gives 10 bytes/ns and the setup cost is 5 ns. The
fit clamps a negative intercept to zero.</p>
</html>"));
end fitTransferLink;
