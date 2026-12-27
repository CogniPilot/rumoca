// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Hardware;
model HostLink "One host and accelerator connection at a fixed allocation and synchronization policy"
  parameter Real uploadNs(min=0) "Fixed submission and completion time, host to device";
  parameter Real downloadNs(min=0) "Fixed submission and completion time, device to host";
  parameter Real uploadBytesPerNs(min=1e-12) "Sustained host to device";
  parameter Real downloadBytesPerNs(min=1e-12) "Sustained device to host";
end HostLink;
