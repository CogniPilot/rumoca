// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Hardware;
model HostLink "One host and accelerator connection at a fixed allocation and synchronization policy"
  parameter Real uploadNs(min=0) "Fixed submission and completion time, host to device";
  parameter Real downloadNs(min=0) "Fixed submission and completion time, device to host";
  parameter Real uploadBytesPerNs(min=1e-12) "Sustained host to device";
  parameter Real downloadBytesPerNs(min=1e-12) "Sustained device to host";
  annotation(Documentation(info="<html>
<p>Specify setup costs in nanoseconds and sustained rates in bytes per nanosecond for each
direction separately. Measure with the same allocation and synchronization policy as the
workload. <a href=\"modelica://Rumoca.Compute.Execution.RoundTrip\">RoundTrip</a> charges
setup only for nonempty transfers.</p>
</html>"));
end HostLink;
