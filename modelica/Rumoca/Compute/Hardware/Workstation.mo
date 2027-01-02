// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Hardware;
model Workstation "One CPU, one GPU and the measured path between them"
  replaceable Ryzen5950X cpu constrainedby Cpu;
  replaceable Rtx3090 gpu constrainedby Gpu;
  HostLink link "Supply the parameters for the deployed driver and host memory policy";
  annotation(Documentation(info="<html>
<p>Combine the CPU and GPU profiles with the link between them. In
<a href=\"modelica://Rumoca.Compute.Execution.RoundTrip\">RoundTrip</a> the link determines
upload and download costs. Supply host and device times separately.</p>
</html>"));
end Workstation;
