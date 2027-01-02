// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute;
package Execution "Workloads mapped to hardware resources"
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.Compute.Execution.Grid\">Grid</a> for a device-time
estimate, then <a href=\"modelica://Rumoca.Compute.Execution.RoundTrip\">RoundTrip</a> to
include data movement. Keep launch costs in the device time and count only bytes that cross
the host boundary for this call.</p>
</html>"));
end Execution;
