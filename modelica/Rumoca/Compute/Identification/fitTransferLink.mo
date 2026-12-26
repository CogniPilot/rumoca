// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
function fitTransferLink "Fit fixed completion cost and sustained transfer rate using two measured anchors"
  input Real smallBytes, largeBytes, smallNs, largeNs;
  output Real setupNs, bytesPerNs;
algorithm
  bytesPerNs := (largeBytes-smallBytes)/(largeNs-smallNs);
  setupNs := max(0,smallNs-smallBytes/bytesPerNs);
end fitTransferLink;
